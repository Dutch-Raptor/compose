//! Markdown scanning and Compose code-block transformation.

use crate::block::{BlockHeader, parse_block_header};
use crate::diag::{At, Error, diagnostics_to_string, line_starts, offset_to_line};
use crate::realise::{EvalResult, FixtureDefinition};
use compose_error_codes::{ErrorCode, lookup};
use compose_library::diag::SourceDiagnostic;
use compose_test_support::Stage;
use pulldown_cmark::{CodeBlockKind, Event, OffsetIter, Options, Parser, Tag};
use std::cmp::PartialEq;
use std::collections::BTreeMap;
use std::iter::Peekable;

/// Controls diagnostic rendering and validation during Markdown transformation.
pub struct Config {
    /// Whether generated diagnostics contain terminal colour escapes.
    pub diag_mode: DiagMode,
    /// How to handle unexpected warnings and errors in code blocks
    pub code_block_error_mode: ErrorHandlingMode,
    /// How to handle warnings and errors in output blocks that don't occur
    pub output_block_error_mode: ErrorHandlingMode,
}

/// Policy for diagnostics associated with a Markdown code or output block.
#[derive(PartialEq, Eq, Clone, Copy, Debug, Hash)]
pub enum ErrorHandlingMode {
    /// Generate Rust assertions for later execution as doctests.
    EmitAsTests,
    /// Validate expectations immediately and fail the transformation on mismatch.
    Error,
    /// Preserve the block without validating diagnostic expectations.
    Ignore,
}

impl Config {
    /// Creates strict configuration with ANSI-coloured diagnostic output.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            diag_mode: DiagMode::Ansi,
            code_block_error_mode: ErrorHandlingMode::Error,
            output_block_error_mode: ErrorHandlingMode::Error,
        }
    }

    /// Enables ANSI colour escapes in generated diagnostics.
    #[must_use]
    pub const fn with_ansi(mut self) -> Self {
        self.diag_mode = DiagMode::Ansi;
        self
    }

    /// Disables colour escapes for stable plain-text output.
    #[must_use]
    pub const fn with_no_color(mut self) -> Self {
        self.diag_mode = DiagMode::NoColor;
        self
    }

    /// Sets how unexpected or missing code-block diagnostics are handled.
    #[must_use]
    pub const fn with_code_block_error_mode(mut self, mode: ErrorHandlingMode) -> Self {
        self.code_block_error_mode = mode;
        self
    }

    /// Sets how unexpected or missing output-block diagnostics are handled.
    #[must_use]
    pub const fn with_output_block_error_mode(mut self, mode: ErrorHandlingMode) -> Self {
        self.output_block_error_mode = mode;
        self
    }
}

impl Default for Config {
    fn default() -> Self {
        Self::new()
    }
}

/// Colour mode used when rendering diagnostics into output blocks.
pub enum DiagMode {
    /// Include ANSI terminal colour escapes.
    Ansi,
    /// Render stable plain text.
    NoColor,
}

/// Intermediate representation of Markdown events and evaluated special blocks.
pub struct Ir<'a> {
    events: Vec<DocIr<'a>>,
}

impl<'a> Ir<'a> {
    fn new() -> Self {
        Self { events: Vec::new() }
    }

    fn push_other(&mut self, event: Event<'a>) {
        if !matches!(self.events.last(), Some(DocIr::Other(_))) {
            self.events.push(DocIr::Other(Vec::new()));
        }

        if let Some(DocIr::Other(events)) = self.events.last_mut() {
            events.push(event);
        } else {
            unreachable!();
        }
    }

    fn push_compose_block(&mut self, block: ComposeBlock) {
        self.events.push(DocIr::ComposeBlock(block));
    }

    fn push_output_block(&mut self, block: OutputBlock) {
        self.events.push(DocIr::OutputBlock(block));
    }
}

enum DocIr<'a> {
    ComposeBlock(ComposeBlock),
    OutputBlock(OutputBlock),
    Other(Vec<Event<'a>>),
}

/// Evaluated Compose fence retained until its associated output blocks are known.
pub struct ComposeBlock {
    display: String,
    line: usize,
    header: String,
    output_uses: Vec<OutputBlockDiags>,
    eval: EvalResult,
    fixture: FixtureDefinition,
    auxiliary: bool,
}

/// Expectations contributed by one output block.
pub struct OutputBlockDiags {
    /// Error codes the output block renders or asserts.
    pub errors: Vec<&'static ErrorCode>,
    /// Warning codes the output block renders or asserts.
    pub warnings: Vec<&'static ErrorCode>,
    /// One-based Markdown line used when reporting an expectation failure.
    pub line_number: usize,
    /// Captured standard output when the block requested it.
    pub stdout: Option<String>,
}

/// Rendered contents of an output fence.
pub struct OutputBlock {
    contents: String,
}

/// Transforms Markdown by evaluating fenced `compose` code blocks and replacing/validating
/// adjacent `output` blocks.
///
/// # Syntax
///
/// A `compose` block executes code in the Compose VM:
///
/// ````markdown
/// ```compose error(E0001) warn(W0002)
/// let a = 3;
/// a = 4; // triggers E0001
/// ```
/// ````
///
/// An optional `output` block follows, specifying which outputs to generate:
///
/// ````markdown
/// Error:
///
/// ```output error(E0001)
/// // the diagnostic will be automatically inserted here
/// ```
/// ````
///
/// You can also emit `stdout` and combine outputs:
///
/// ````markdown
/// ```output error(E0001) warn(W0002) stdout
/// ````
///
/// # Hiding Setup Lines
///
/// Any line in a `compose` block starting with `#` is *executed* but *not shown* in the final
/// output. This is useful for setup:
///
/// ```compose
/// ## let name = "Alice";
/// println("Hello,", name, "!");
/// ```
///
/// # Errors
///
/// - Returns an [`Error`] if an expected diagnostic is missing
/// - Or if an unexpected diagnostic occurs
/// - Or if the code block header is malformed
///
/// # Config
///
/// Output formatting is controlled by the [`Config`] parameter. Use `Config::no_color()`
/// to emit raw text (suitable for CI diffs), or `Config::ansi()` for colored output.
///
/// # Example
///
/// `````
/// use compose_doc::{transform_markdown, Config};
/// let markdown = r#"
/// ```compose stage(check) error(E0004)
/// let a = 4;
/// a = 5;
/// ```
///
/// ```output error(E0004)
/// // autogenerated
/// ```
/// "#;
///
/// let rendered = transform_markdown(markdown, &Config::new().with_no_color()).unwrap();
/// assert_eq!(rendered.trim(), r#"
/// ````compose stage(check) error(E0004)
/// let a = 4;
/// a = 5;
/// ````
///
/// ````text
/// error[E0004]: cannot reassign to a variable declared as immutable
///   ┌─ main.comp:2:1
///   │
/// 1 │ let a = 4;
///   │     - was defined as immutable here
/// 2 │ a = 5;
///   │ ^ is immutable
///   │
///   = note: variables are immutable by default
///   = help: make the variable mutable by writing `let mut`
///   = help: for more information about this error, try `compose explain E0004`
/// ````
/// "#.trim());
/// `````
pub fn transform_markdown(input: &str, config: &Config) -> Result<String, Error> {
    let line_starts = line_starts(input, 0).collect::<Vec<_>>();

    let mut parser = Parser::new_ext(
        input,
        Options::ENABLE_SUBSCRIPT
            | Options::ENABLE_SUPERSCRIPT
            | Options::ENABLE_TABLES
            | Options::ENABLE_STRIKETHROUGH
            | Options::ENABLE_FOOTNOTES
            | Options::ENABLE_GFM
            | Options::ENABLE_MATH,
    )
    .into_offset_iter()
    .peekable();
    let groups = collect_example_groups(input)?;
    let events = rewrite_code_blocks(&line_starts, &mut parser, config, &groups)?;

    let mut result = String::new();
    pulldown_cmark_to_cmark::cmark(events.into_iter(), &mut result)
        .map_err(|err| format!("failed to convert events to cmark: {err}"))
        .at(0)?;
    Ok(result)
}

fn collect_example_groups(input: &str) -> Result<BTreeMap<String, FixtureDefinition>, Error> {
    // Group collection is a separate pass because auxiliary files may appear
    // after their entrypoint. Evaluation must always see the complete fixture.
    let starts: Vec<_> = line_starts(input, 0).collect();
    let mut parser = Parser::new_ext(input, Options::all())
        .into_offset_iter()
        .peekable();
    let mut entries = BTreeMap::new();
    let mut files = BTreeMap::<String, BTreeMap<String, String>>::new();
    while let Some((event, offset)) = parser.next() {
        if let Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(info))) = event {
            let line = offset_to_line(&starts, offset.start);
            let meta = parse_block_header(info.as_ref()).at(line)?;
            if meta.lang != "compose" {
                continue;
            }
            let (_, raw) = parse_code_block(&mut parser);
            let Some(name) = meta.example.clone() else {
                continue;
            };
            if meta.entrypoint.is_some() {
                if entries
                    .insert(name, FixtureDefinition::new(&raw, &meta))
                    .is_some()
                {
                    return Err("duplicate example entrypoint").at(line);
                }
            } else if let Some(path) = meta.file {
                if files.entry(name).or_default().insert(path, raw).is_some() {
                    return Err("duplicate example file").at(line);
                }
            } else {
                return Err("named compose fences need entrypoint(path) or file(path)").at(line);
            }
        }
    }
    for (name, additions) in files {
        let entry = entries
            .get_mut(&name)
            .ok_or("named example has no entrypoint")
            .at(0)?;
        if additions.contains_key(&entry.entrypoint) {
            return Err("duplicate example entry file").at(0);
        }
        entry.files = additions.into_iter().collect();
    }
    Ok(entries)
}

/// Performs a two-pass rewrite of the Markdown, replacing `compose` and `output` blocks with
/// their rendered output.
///
/// Depending on configuration options, rust doc tests can be emitted for inclusion in generated
/// doc comments.
fn rewrite_code_blocks<'a>(
    line_starts: &[usize],
    parser: &mut Peekable<OffsetIter<'a>>,
    config: &Config,
    groups: &BTreeMap<String, FixtureDefinition>,
) -> Result<Vec<Event<'a>>, Error> {
    let mut evaluations = BTreeMap::<String, EvalResult>::new();
    let mut ir = Ir::new();

    while let Some((event, offset)) = parser.next() {
        match &event {
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(info))) => {
                let line = offset_to_line(line_starts, offset.start);
                let meta = parse_block_header(info.as_ref()).at(line)?;

                match meta.lang.as_str() {
                    "compose" => {
                        let (code, raw) = parse_code_block(parser);
                        let fixture = if let Some(name) = &meta.example {
                            groups
                                .get(name)
                                .ok_or("missing named example")
                                .at(line)?
                                .clone()
                        } else {
                            FixtureDefinition::new(&raw, &meta)
                        };
                        let eval = if let Some(name) = &meta.example {
                            // Each named fixture executes once even though every
                            // source fence is emitted at its original location.
                            if let Some(eval) = evaluations.get(name) {
                                eval.clone()
                            } else {
                                let eval = fixture.evaluate().at(line)?;
                                evaluations.insert(name.clone(), eval.clone());
                                eval
                            }
                        } else {
                            fixture.evaluate().at(line)?
                        };

                        ir.push_compose_block(ComposeBlock {
                            display: code,
                            line,
                            header: info.to_string(),
                            output_uses: vec![],
                            eval,
                            fixture,
                            auxiliary: meta.file.is_some(),
                        });
                    }
                    "output" => {
                        let last_compose_block = ir
                            .events
                            .iter_mut()
                            .rev()
                            .find_map(|v| match v {
                                DocIr::ComposeBlock(block)
                                    if !block.auxiliary
                                        && meta.example.as_ref().is_none_or(|name| {
                                            parse_block_header(&block.header)
                                                .ok()
                                                .and_then(|h| h.example)
                                                .as_ref()
                                                == Some(name)
                                        }) =>
                                {
                                    Some(block)
                                }
                                _ => None,
                            })
                            .ok_or("missing preceding compose block")
                            .at(line)?;

                        if meta.example.is_none()
                            && parse_block_header(&last_compose_block.header)
                                .ok()
                                .is_some_and(|h| h.example.is_some())
                        {
                            return Err("grouped output must name its example").at(line);
                        }

                        let (output, diags) = parse_output_block(
                            parser,
                            &last_compose_block.eval,
                            &meta,
                            line,
                            config,
                        )?;

                        last_compose_block.output_uses.push(diags);

                        ir.push_output_block(output);
                    }
                    _ => ir.push_other(event.clone()),
                }
            }
            _ => {
                ir.push_other(event.clone());
            }
        }
    }

    let mut events = Vec::new();
    for block in ir.events {
        match block {
            DocIr::ComposeBlock(compose_block) => {
                if compose_block.auxiliary {
                    events.extend(emit_code_block(compose_block.header, compose_block.display));
                    continue;
                }
                if config.output_block_error_mode == ErrorHandlingMode::Error {
                    verify_output_block_errors_and_warnings(&compose_block)?;
                }
                match config.code_block_error_mode {
                    ErrorHandlingMode::EmitAsTests => {
                        let meta =
                            parse_block_header(&compose_block.header).at(compose_block.line)?;
                        let mut rust_test = code_block_as_rust_test(
                            &compose_block.fixture,
                            &meta,
                            compose_block.line,
                        )?;

                        if config.output_block_error_mode == ErrorHandlingMode::EmitAsTests {
                            emit_output_diags_tests(&compose_block.output_uses, &mut rust_test);
                        }

                        let language = if compose_block.eval.pending_execution {
                            "rust,ignore"
                        } else {
                            "rust"
                        };
                        events.extend(emit_code_block(language.to_string(), rust_test));
                    }
                    ErrorHandlingMode::Error => {
                        let meta =
                            parse_block_header(&compose_block.header).at(compose_block.line)?;
                        let (expected_errors, expected_warnings) =
                            parse_expected_errors_and_warnings(&meta).at(compose_block.line)?;
                        let eval_result = &compose_block.eval;

                        verify_warnings_and_errors(
                            &eval_result,
                            &expected_errors,
                            &expected_warnings,
                        )
                        .at(compose_block.line)?;

                        events.extend(emit_code_block(
                            compose_block.header.to_string(),
                            compose_block.display,
                        ));
                    }
                    ErrorHandlingMode::Ignore => {
                        events.extend(emit_code_block(
                            compose_block.header.to_string(),
                            compose_block.display,
                        ));
                    }
                }
            }
            DocIr::OutputBlock(output) => {
                events.extend(emit_code_block("text".to_string(), output.contents));
            }
            DocIr::Other(e) => events.extend(e),
        }
    }

    Ok(events)
}

/// Resolves error and warning names, returning them in that order.
///
/// Unknown names are rejected instead of being deferred to evaluation.
pub(crate) fn parse_expected_errors_and_warnings(
    meta: &BlockHeader,
) -> Result<(Vec<&ErrorCode>, Vec<&ErrorCode>), String> {
    let expected_errors = meta
        .expected_errors
        .iter()
        .map(|code| lookup(code).ok_or_else(|| format!("{code} is not a valid error code")))
        .collect::<Result<Vec<_>, _>>()?;

    let expected_warnings = meta
        .expected_warnings
        .iter()
        .map(|code| lookup(code).ok_or(format!("{code} is not a valid warning code")))
        .collect::<Result<Vec<_>, _>>()?;

    Ok((expected_errors, expected_warnings))
}

/// Emits tests for error and warning annotations in output blocks.
///
/// Ensures that the interpreter actually raised warnings and errors the output block wants to show
///
/// Expects an EvalResult named `result` to be defined.
fn emit_output_diags_tests(output_diags: &[OutputBlockDiags], rust_test: &mut String) {
    rust_test.push_str("\n");
    for output_use in output_diags {
        if let Some(stdout) = &output_use.stdout {
            rust_test.push_str(&format!("# assert_eq!(world.stdout(), {stdout:?});\n"));
        }
        for error in &output_use.errors {
            rust_test.push_str(&format!(
                "# assert!(errors.iter().any(|e| e.code.map(|c| c.code) == Some(\"{error}\")), \"Output block expected error code {error} at line {line}\");\n",
                error = error.code, line = output_use.line_number));
        }

        for warning in &output_use.warnings {
            rust_test.push_str(&format!(
                "# assert!(warnings.iter().any(|e| e.code.map(|c| c.code) == Some(\"{warning}\")), \"Output block expected warning code {warning} at line {line}\");\n",
                warning = warning.code, line = output_use.line_number));
        }
    }
}

fn verify_output_block_errors_and_warnings(compose_block: &ComposeBlock) -> Result<(), Error> {
    for output_use in &compose_block.output_uses {
        for error in &output_use.errors {
            if !compose_block
                .eval
                .errors
                .iter()
                .any(|e| e.code.map(|c| c.code) == Some(error.code))
            {
                return Err(format!(
                    "Output block expected error code {error} at line {line}",
                    error = error.code,
                    line = output_use.line_number
                ))
                .at(output_use.line_number);
            }
        }

        for warning in &output_use.warnings {
            if !compose_block
                .eval
                .warnings
                .iter()
                .any(|w| w.code.map(|c| c.code) == Some(warning.code))
            {
                return Err(format!(
                    "Output block expected warning code {warning} at line {line}",
                    warning = warning.code,
                    line = output_use.line_number
                ))
                .at(output_use.line_number);
            }
        }
    }
    Ok(())
}

fn verify_warnings_and_errors(
    eval_result: &EvalResult,
    expected_errors: &[&ErrorCode],
    expected_warnings: &[&ErrorCode],
) -> Result<(), String> {
    // Check the reached stage before code equality: an upstream diagnostic may
    // use the same registered code as the target layer but proves less.
    let expected_stage = if eval_result.pending_execution {
        Stage::Check
    } else {
        eval_result.target
    };
    if eval_result.reached != expected_stage {
        return Err(format!(
            "unexpected {:?} failure before {:?}: {}",
            eval_result.reached,
            eval_result.target,
            diagnostics_to_string(
                &eval_result.world.authored_world(),
                &eval_result.errors,
                &[],
                &Config::new().with_no_color()
            )
        ));
    }
    let codes_match = |diagnostics: &[SourceDiagnostic], expected: &[&ErrorCode]| {
        let mut actual: Vec<_> = diagnostics
            .iter()
            .map(|d| d.code.map_or("<uncoded>", |c| c.code))
            .collect();
        let mut expected: Vec<_> = expected.iter().map(|c| c.code).collect();
        actual.sort();
        expected.sort();
        actual == expected
    };
    if !codes_match(&eval_result.errors, expected_errors) {
        let errors_str = diagnostics_to_string(
            &eval_result.world.authored_world(),
            &eval_result.errors,
            &[],
            &Config::new().with_no_color(),
        );
        return Err(format!(
            "expected errors: {expected_errors:?}, got:\n{errors_str}"
        ));
    }

    if !codes_match(&eval_result.warnings, expected_warnings) {
        let warnings_str = diagnostics_to_string(
            &eval_result.world.authored_world(),
            &[],
            &eval_result.warnings,
            &Config::new().with_no_color(),
        );
        return Err(format!(
            "expected warnings: {expected_warnings:?}, got:\n{warnings_str}"
        ));
    }

    Ok(())
}

fn code_block_as_rust_test(
    fixture: &FixtureDefinition,
    meta: &BlockHeader,
    line: usize,
) -> Result<String, Error> {
    // Generate through the same FixtureDefinition used by eager rendering. This
    // keeps doctest source contexts, recovery, and auxiliary files in lockstep.
    let (expected_errors, expected_warnings) = parse_expected_errors_and_warnings(meta).at(line)?;

    let mut code = String::new();
    code.push_str(
        "# use ::compose_test_support::{TestWorld, body, module, AnalysisContract, Stage};\n",
    );
    code.push_str("# use ::compose_error_codes::*;\n");
    code.push_str(&format!(
        "# let expected_errors: Vec<&::compose_error_codes::ErrorCode> = vec![{}];\n",
        expected_errors
            .iter()
            .map(|e| format!("lookup(\"{}\").unwrap()", e.code))
            .collect::<Vec<_>>()
            .join(", ")
    ));
    code.push_str(&format!(
        "# let expected_warnings: Vec<&::compose_error_codes::ErrorCode> = vec![{}];\n",
        expected_warnings
            .iter()
            .map(|e| format!("lookup(\"{}\").unwrap()", e.code))
            .collect::<Vec<_>>()
            .join(", ")
    ));
    let source = if fixture.module {
        format!("module({:?})", fixture.text)
    } else {
        format!("body({:?}).returns({:?})", fixture.text, fixture.returns)
    };
    code.push_str(&format!(
        "# let world = TestWorld::builder().entrypoint({:?}, {source})",
        fixture.entrypoint
    ));
    for (path, text) in &fixture.files {
        code.push_str(&format!("\n# .file({path:?}, {text:?})"));
    }
    code.push_str("\n# .build().expect(\"documentation fixture\");\n");
    let mut contract = format!(
        "AnalysisContract::ordinary(Stage::{:?})",
        fixture.contract.target
    );
    for (stage, codes) in &fixture.contract.upstream {
        contract.push_str(&format!(".recovering(Stage::{stage:?}, {codes:?})"));
    }
    code.push_str(&format!(
        "# let result = ::compose_types::fixture::check_fixture(&world, &{contract}).expect(\"documentation fixture analysis\");\n"
    ));
    code.push_str("# let errors = result.errors();\n");
    code.push_str("# let warnings = &result.frontend.warnings;\n");
    code.push_str("# let mut actual_errors: Vec<_> = errors.iter().map(|d| d.code.map_or(\"<uncoded>\", |c| c.code)).collect();\n");
    code.push_str(
        "# let mut wanted_errors: Vec<_> = expected_errors.iter().map(|e| e.code).collect();\n",
    );
    code.push_str(
        "# actual_errors.sort(); wanted_errors.sort(); assert_eq!(actual_errors, wanted_errors);\n",
    );
    code.push_str("# let mut actual_warnings: Vec<_> = warnings.iter().map(|d| d.code.map_or(\"<uncoded>\", |c| c.code)).collect();\n");
    code.push_str(
        "# let mut wanted_warnings: Vec<_> = expected_warnings.iter().map(|e| e.code).collect();\n",
    );
    code.push_str("# actual_warnings.sort(); wanted_warnings.sort(); assert_eq!(actual_warnings, wanted_warnings);\n");
    if fixture.contract.target == Stage::Run {
        code.push_str("// Execution pending: this example is statically checked until the typed-IR runtime is available.");
    }

    Ok(code)
}

/// Splits a code fence into visible text and executable raw source.
///
/// Lines whose first non-whitespace characters are `# ` are omitted from display
/// after removing that prefix, but retain their indentation in raw source.
fn parse_code_block(parser: &mut Peekable<OffsetIter<'_>>) -> (String /*display*/, String /*raw*/) {
    let mut display = String::new();
    let mut raw = String::new();

    while let Some((Event::Text(text), _)) = parser.peek() {
        for line in text.lines() {
            let trimmed = line.trim_start();
            let indent_len = line.len() - trimmed.len();

            if let Some(stripped) = trimmed.strip_prefix("# ") {
                // Strip `#` but keep the original indentation
                raw.push_str(&line[..indent_len]); // leading spaces
                raw.push_str(stripped); // the rest of the line after `# `
                if !raw.ends_with('\n') {
                    raw.push('\n');
                }
                // Do not include in display
            } else {
                raw.push_str(line);
                if !raw.ends_with('\n') {
                    raw.push('\n');
                }

                display.push_str(line);
                if !display.ends_with('\n') {
                    display.push('\n');
                }
            }
        }
        parser.next();
    }

    (display, raw)
}

fn parse_output_block(
    parser: &mut Peekable<OffsetIter<'_>>,
    last_eval: &EvalResult,
    meta: &BlockHeader,
    line: usize,
    config: &Config,
) -> Result<(OutputBlock, OutputBlockDiags), Error> {
    // Existing fence contents are generated output and never input. Re-rendering
    // therefore stays idempotent and cannot preserve stale diagnostics.
    let mut content = String::new();

    while let Some((Event::Text(_), _)) = parser.peek() {
        parser.next(); // discard any content in the code block
    }

    let mut diags = OutputBlockDiags {
        errors: vec![],
        warnings: vec![],
        line_number: line,
        stdout: (meta.stdout && !last_eval.pending_execution).then(|| last_eval.stdout.clone()),
    };

    for warning in &meta.expected_warnings {
        if let Ok(diag) = find_diag(&last_eval.warnings, warning, line) {
            content.push_str(&diagnostics_to_string(
                &last_eval.world.authored_world(),
                &[],
                &[diag.clone()],
                config,
            ));
        }

        diags.warnings.push(lookup(warning).unwrap());
    }

    for error in &meta.expected_errors {
        if let Ok(diag) = find_diag(&last_eval.errors, error, line) {
            content.push_str(&diagnostics_to_string(
                &last_eval.world.authored_world(),
                &[diag.clone()],
                &[],
                config,
            ));
        }

        diags.errors.push(lookup(error).unwrap());
    }

    if meta.stdout {
        content.push_str(&last_eval.stdout);
    }

    let output = OutputBlock { contents: content };

    Ok((output, diags))
}

fn find_diag<'a>(
    diags: &'a [SourceDiagnostic],
    code_str: &str,
    line: usize,
) -> Result<&'a SourceDiagnostic, Error> {
    let code = lookup(code_str)
        .ok_or_else(|| format!("unknown code: {code_str}"))
        .at(line)?;

    diags
        .iter()
        .find(|d| d.code == Some(code))
        .ok_or_else(|| format!("expected diagnostic code {code_str}"))
        .at(line)
}

fn emit_code_block<'a>(lang: String, code: String) -> Vec<Event<'a>> {
    vec![
        Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(lang.into()))),
        Event::Text(code.into()),
    ]
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_code_block_strips_hash_lines() {
        let input = "```compose\n# let a = 1;\nlet b = a + 1;\n```";
        let mut parser = Parser::new(input).into_offset_iter().peekable();
        // consume the opening ```compose
        parser.next();

        let (display, raw) = parse_code_block(&mut parser);

        assert_eq!(display.trim(), "let b = a + 1;");
        assert_eq!(raw.trim(), "let a = 1;\nlet b = a + 1;");
    }
}
