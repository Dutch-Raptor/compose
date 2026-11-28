//! Follow-on diagnostics of broken programs, checked over a mutated corpus.
//!
//! The corpus is a few broken probes and token-level mutations of every example that
//! checks cleanly as a single module, or as a function body when it has top-level
//! statements, which only an entry module may have. Each input with a syntax error is
//! checked in full. A diagnostic that is not a syntax error and lies inside a statement
//! that contains one is a cascade: analysis reported the broken statement a second time.
//!
//! Validation diagnostics, which report liberal shapes, are counted on their own rather
//! than as follow-on diagnostics. Shape probes, one per liberal shape, are checked whether
//! or not they have a syntax error, and list every diagnostic they report.
//!
//! The run must not panic, and its report must equal `tests/recovery/baseline.txt`.
//! Regenerate the baseline with `UPDATE_RECOVERY_BASELINE=1` and review the diff.

use std::fmt::Write as _;
use std::io::{Read, Write};
use std::ops::Range;
use std::panic::{self, AssertUnwindSafe};
use std::path::{Path, PathBuf};

use compose_library::diag::{DiagnosticPolicy, FileError, FileResult, SourceDiagnostic};
use compose_library::{Library, World};
use compose_syntax::{FileId, Lexer, LinkedNode, Source, SyntaxKind};
use compose_types::check_file;

/// Broken function bodies whose analysis the recovery milestones track.
const PROBES: &[(&str, &str)] = &[
    ("missing-rhs", "let a = 1;\nlet x = 1 +\nlet b: Int = a;"),
    ("missing-rhs-typed-use", "let x = 1 +\nlet y: Str = x;"),
    (
        "missing-initializer",
        "let x = ;\nlet y = x + 1;\nlet z: Str = y;",
    ),
    ("wrong-operand", "let x = \"a\" + ;"),
    ("missing-operand", "let a = -;\nlet b = !;"),
    ("missing-index", "let v = [1, 2];\nlet i = v[];"),
    (
        "missing-call-argument",
        "fn f(a: Int, b: Int, c: Int) -> Int { a + b + c }\nlet r: Int = f(1, , 3);",
    ),
    (
        "missing-field",
        "class P { x: Int }\nlet p = P { x: 1 };\nlet q = p.;",
    ),
    (
        "broken-body",
        "fn f() -> Int { let x = ; x + 1 }\nlet n: Int = f();",
    ),
    ("broken-condition", "let x = if { 1 } else { 2 };"),
    ("missing-let-pattern", "let = 4;\nlet y = 2;"),
];

/// Function bodies that each hold one liberal shape among statements that use it.
const SHAPE_PROBES: &[(&str, &str)] = &[
    (
        "public-block-item",
        "pub fn helper() -> Int { 1 }
let x = helper();
let y: Str = x;",
    ),
    (
        "public-let",
        "pub let x = 1;
let y: Str = x;",
    ),
    (
        "named-argument-equals",
        "fn f(a: Int, b: Int = 0) -> Int { a + b }
let r = f(1, b = 2);
let s: Str = r;",
    ),
];

/// Mutations generated per kind and source, spread evenly over the source.
const MUTATIONS_PER_KIND: usize = 24;

/// One program the run checks.
struct Input {
    name: String,
    text: String,
}

/// Totals over the whole run, rendered into the baseline.
#[derive(Default)]
struct Report {
    /// Inputs that parsed with at least one syntax error.
    broken: usize,
    /// Diagnostics other than syntax and validation diagnostics across those inputs.
    follow_on: usize,
    /// Validation diagnostics across those inputs.
    validation: usize,
    /// The follow-on diagnostics that lie inside a broken statement.
    cascades: usize,
    /// How often each cascade message occurs, with quoted names and types elided, and the
    /// first input that reported it.
    cascade_messages: std::collections::BTreeMap<String, (usize, String)>,
    /// Each probe's follow-on diagnostics, marked when they are cascades.
    probes: Vec<(String, Vec<String>)>,
    /// Each shape probe's diagnostics, marked as syntax, validation, or semantic.
    shapes: Vec<(String, Vec<String>)>,
    /// Inputs whose check panicked, with the panic message.
    panics: Vec<(String, String)>,
}

#[test]
fn recovery_corpus_matches_the_recorded_baseline() {
    let library = compose_test_support::TestWorld::builder()
        .entrypoint("check.cmps", compose_test_support::module(""))
        .build()
        .expect("empty fixture")
        .library;
    let report = run(&library, &corpus(&library));
    let actual = report.render();
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/recovery/baseline.txt");
    if std::env::var_os("UPDATE_RECOVERY_BASELINE").is_some() {
        std::fs::create_dir_all(path.parent().expect("baseline directory")).expect("create");
        std::fs::write(&path, &actual).expect("write baseline");
        return;
    }
    let expected = std::fs::read_to_string(&path).unwrap_or_default();
    assert!(
        expected.replace("\r\n", "\n") == actual,
        "recovery corpus changed; rerun with UPDATE_RECOVERY_BASELINE=1 and review.\n\
         expected:\n{expected}\nactual:\n{actual}"
    );
}

/// Returns the shape probes and probes, then the clean examples and their mutations.
fn corpus(library: &Library) -> Vec<Input> {
    let shapes = SHAPE_PROBES.iter().map(|(name, text)| Input {
        name: format!("shape/{name}"),
        text: as_body(text),
    });
    let probes = PROBES.iter().map(|(name, text)| Input {
        name: format!("probe/{name}"),
        text: as_body(text),
    });
    let mut inputs: Vec<Input> = shapes.chain(probes).collect();
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../examples");
    let mut files = Vec::new();
    collect_programs(&root, &mut files);
    files.sort();
    for file in files {
        let module = std::fs::read_to_string(&file).expect("example");
        let text = if checks_cleanly(library, &module) {
            module
        } else if checks_cleanly(library, &as_body(&module)) {
            as_body(&module)
        } else {
            continue;
        };
        let name = file
            .strip_prefix(&root)
            .expect("under examples")
            .to_string_lossy()
            .replace('\\', "/");
        inputs.extend(mutations(&name, &text));
    }
    inputs
}

/// Wraps `text` in a function so its statements form a body.
fn as_body(text: &str) -> String {
    format!(
        "fn corpus() {{
{text}
}}
"
    )
}

/// Adds every `.cmps` file under `dir` to `files`.
fn collect_programs(dir: &Path, files: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).expect("examples directory") {
        let path = entry.expect("entry").path();
        if path.is_dir() {
            collect_programs(&path, files);
        } else if path.extension().is_some_and(|ext| ext == "cmps") {
            files.push(path);
        }
    }
}

/// Returns whether `text` checks without diagnostics as a single module.
fn checks_cleanly(library: &Library, text: &str) -> bool {
    let world = MemoryWorld::new(library, text);
    panic::catch_unwind(AssertUnwindSafe(|| check_file(&world)))
        .ok()
        .and_then(Result::ok)
        .is_some_and(|result| result.source_diagnostics().is_empty())
}

/// Checks every broken input and totals its diagnostics.
fn run(library: &Library, inputs: &[Input]) -> Report {
    let mut report = Report::default();
    let hook = panic::take_hook();
    panic::set_hook(Box::new(|_| {}));
    for input in inputs {
        let world = MemoryWorld::new(library, &input.text);
        let root = world.source.root_node();
        let shape = input.name.starts_with("shape/");
        if !shape && root.errors().is_empty() {
            continue;
        }
        if !shape {
            report.broken += 1;
        }
        let result = match panic::catch_unwind(AssertUnwindSafe(|| check_file(&world))) {
            Ok(result) => result.expect("in-memory source"),
            Err(payload) => {
                let message = payload
                    .downcast_ref::<String>()
                    .map(String::as_str)
                    .or_else(|| payload.downcast_ref::<&str>().copied())
                    .unwrap_or("non-string panic payload");
                report.panics.push((input.name.clone(), message.to_owned()));
                continue;
            }
        };
        let broken = broken_statements(&world.source);
        let syntax_spans: Vec<_> = root.errors().into_iter().map(|e| e.span).collect();
        let validation: Vec<SourceDiagnostic> = compose_syntax::validate(root)
            .into_iter()
            .map(SourceDiagnostic::from)
            .collect();
        if shape {
            let messages = result
                .source_diagnostics()
                .iter()
                .map(|diagnostic| {
                    let kind = if syntax_spans.contains(&diagnostic.span) {
                        "syntax"
                    } else if is_validation(&validation, diagnostic) {
                        "validation"
                    } else {
                        "semantic"
                    };
                    format!("{kind} {} {}", at(diagnostic), diagnostic.message)
                })
                .collect();
            report.shapes.push((input.name.clone(), messages));
            continue;
        }
        let mut messages = Vec::new();
        for diagnostic in result.source_diagnostics() {
            if syntax_spans.contains(&diagnostic.span) {
                continue;
            }
            if is_validation(&validation, &diagnostic) {
                report.validation += 1;
                continue;
            }
            report.follow_on += 1;
            let cascade = diagnostic
                .span
                .range()
                .is_some_and(|range| broken.iter().any(|statement| contains(statement, &range)));
            report.cascades += usize::from(cascade);
            if cascade {
                report
                    .cascade_messages
                    .entry(elide_quoted(&diagnostic.message))
                    .or_insert_with(|| (0, input.name.clone()))
                    .0 += 1;
            }
            let kind = if cascade { "cascade" } else { "follow-on" };
            messages.push(format!("{kind} {} {}", at(&diagnostic), diagnostic.message));
        }
        if input.name.starts_with("probe/") {
            report.probes.push((input.name.clone(), messages));
        }
    }
    panic::set_hook(hook);
    report
}

/// Whether `diagnostic` is the rendering of one of the input's validation diagnostics.
fn is_validation(validation: &[SourceDiagnostic], diagnostic: &SourceDiagnostic) -> bool {
    validation
        .iter()
        .any(|v| v.span == diagnostic.span && v.message == diagnostic.message)
}

/// Renders where `diagnostic` is reported, as a byte range or `detached`.
fn at(diagnostic: &SourceDiagnostic) -> String {
    diagnostic.span.range().map_or_else(
        || "detached".to_owned(),
        |r| format!("{}..{}", r.start, r.end),
    )
}

/// Replaces each backquoted name in `message` with `_`, so messages group by shape.
fn elide_quoted(message: &str) -> String {
    let mut out = String::new();
    for (index, part) in message.split('`').enumerate() {
        out.push_str(if index % 2 == 1 { "_" } else { part });
    }
    out.split_whitespace()
        .map(|word| match word {
            "Int" | "Bool" | "String" | "()" => "T",
            word => word,
        })
        .collect::<Vec<_>>()
        .join(" ")
}

/// Returns whether `outer` covers `inner`, treating an empty `inner` at either end as inside.
const fn contains(outer: &Range<usize>, inner: &Range<usize>) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

/// Returns the byte ranges of the innermost statements that contain a syntax error.
///
/// A statement is a child of a statement list: a module's contents, or a block's code.
fn broken_statements(source: &Source) -> Vec<Range<usize>> {
    fn visit(node: &LinkedNode<'_>, out: &mut Vec<Range<usize>>) -> bool {
        let in_list = matches!(
            node.node().kind(),
            SyntaxKind::Code | SyntaxKind::CodeBlock | SyntaxKind::ModuleContents
        );
        let mut nested = false;
        for child in node.children() {
            let child_nested = visit(&child, out);
            nested |= child_nested;
            if in_list && !child_nested && !child.node().errors().is_empty() {
                out.push(child.range());
                nested = true;
            }
        }
        nested
    }
    let mut out = Vec::new();
    visit(&LinkedNode::new(source.root_node()), &mut out);
    out
}

/// Returns token deletions, line deletions, and truncations of `text`.
fn mutations(name: &str, text: &str) -> Vec<Input> {
    let tokens = tokens(text);
    let lines = lines(text);
    let mut inputs = Vec::new();
    let mut push = |kind: &str, index: usize, edit: Range<usize>| {
        inputs.push(Input {
            name: format!("{name}#{kind}@{index}"),
            text: format!("{}{}", &text[..edit.start], &text[edit.end..]),
        });
    };
    for index in sample(tokens.len()) {
        push("delete", index, tokens[index].clone());
    }
    for index in sample(lines.len()) {
        push("delete-line", index, lines[index].clone());
    }
    for index in sample(tokens.len()) {
        push("truncate", index, tokens[index].start..text.len());
    }
    inputs
}

/// Returns the byte ranges of the significant tokens of `text`.
fn tokens(text: &str) -> Vec<Range<usize>> {
    let mut lexer = Lexer::new(text, FileId::fake("recovery.cmps"));
    let mut start = 0;
    let mut tokens = Vec::new();
    loop {
        let (kind, node) = lexer.next();
        if kind == SyntaxKind::End {
            break;
        }
        let end = start + node.text().len();
        if !kind.is_trivia() {
            tokens.push(start..end);
        }
        start = end;
    }
    tokens
}

/// Returns the byte range of each line of `text`, including its line break.
fn lines(text: &str) -> Vec<Range<usize>> {
    let mut start = 0;
    let mut lines = Vec::new();
    for line in text.split_inclusive('\n') {
        lines.push(start..start + line.len());
        start += line.len();
    }
    lines
}

/// Returns at most [`MUTATIONS_PER_KIND`] indices below `count`, spread evenly.
fn sample(count: usize) -> impl Iterator<Item = usize> {
    let step = count.div_ceil(MUTATIONS_PER_KIND).max(1);
    (0..count).step_by(step)
}

impl Report {
    /// Renders the report in the baseline format.
    fn render(&self) -> String {
        let mut out = String::new();
        out.push_str(
            "# Recovery corpus baseline, compared by compose-types/tests/recovery_corpus.rs.\n",
        );
        out.push_str("# Regenerate with UPDATE_RECOVERY_BASELINE=1 and review the diff.\n");
        writeln!(out, "broken {}", self.broken).expect("a String accepts writes");
        writeln!(out, "follow-on {}", self.follow_on).expect("a String accepts writes");
        writeln!(out, "validation {}", self.validation).expect("a String accepts writes");
        writeln!(out, "cascades {}", self.cascades).expect("a String accepts writes");
        let mut messages: Vec<_> = self.cascade_messages.iter().collect();
        messages.sort_by(|a, b| b.1.0.cmp(&a.1.0).then(a.0.cmp(b.0)));
        for (message, (count, example)) in messages {
            writeln!(out, "  {count} {message} (first in {example})")
                .expect("a String accepts writes");
        }
        for (name, messages) in self.shapes.iter().chain(&self.probes) {
            writeln!(out, "{name}").expect("a String accepts writes");
            for message in messages {
                writeln!(out, "  {message}").expect("a String accepts writes");
            }
        }
        for (name, message) in &self.panics {
            let first = message.lines().next().unwrap_or_default();
            writeln!(out, "panic {name}: {first}").expect("a String accepts writes");
        }
        out
    }
}

/// A world holding one in-memory module, so each input is checked without touching disk.
struct MemoryWorld<'l> {
    source: Source,
    library: &'l Library,
}

impl<'l> MemoryWorld<'l> {
    fn new(library: &'l Library, text: &str) -> Self {
        Self {
            source: Source::new(FileId::fake("recovery.cmps"), text.to_owned()),
            library,
        }
    }
}

impl World for MemoryWorld<'_> {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Tests never run programs, so they observe a fixed clock.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn diagnostic_policy(&self) -> DiagnosticPolicy {
        DiagnosticPolicy::default()
    }
    fn entry_point(&self) -> FileId {
        self.source.id()
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        if id == self.source.id() {
            Ok(self.source.clone())
        } else {
            Err(FileError::NotFound(id.path().0.clone()))
        }
    }
    fn library(&self) -> &Library {
        self.library
    }
    fn write(
        &self,
        _: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Ok(())
    }
    fn read(&self, _: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        Ok(())
    }
}
