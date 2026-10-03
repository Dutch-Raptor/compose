# Compose formatter design

Status: interview decisions settled through Q18 and confirmed by the user;
implementation complete and verified.

## Settled decisions

- Provide whole-document LSP formatting and `compose fmt`, including `--check`
  for CI. Selection formatting is deferred.
- Use one standard Compose style, with rustfmt as the layout baseline: four-space
  indentation, same-line opening braces, and line width as the only configurable
  style setting.
- Preserve comments, literal spelling, declaration order, and import order.
  Permit whitespace/layout changes and necessary trailing commas. Import
  organization and other syntax rewrites are separate actions.
- Decline formatting on syntax errors without changing the file. Type errors do
  not prevent formatting. Formatting incomplete code is deferred.
- Use the compiler's lossless syntax tree in a shared formatter library for the
  CLI and LSP. Verify idempotence, parsing preservation, and documentation attachment.
- Bare `compose fmt` formats every `.cmps` file in the current package, excluding
  nested packages and generated/build directories. Support explicit files,
  directories, and stdin; formatting does not depend on root-module reachability.
- For multiple inputs, format valid files and leave malformed files untouched,
  report failures, and exit unsuccessfully. `--check` never writes and fails for
  syntax errors or formatting differences.
- Default line width is 100 columns. Configure it in `compose.toml`, with a CLI
  flag overriding it for that invocation. CLI and LSP share project configuration;
  editor indentation options do not override four-space indentation.
- Preserve comment text and attachment without reflowing prose; indentation may
  change. Preserve at most one blank line between ordinary constructs. Support
  `// fmt: off` and `// fmt: on` regions for deliberate manual layouts.
- Expand nonempty function bodies and class declarations. Keep short single-expression
  lambdas and class literals compact; expand lambdas containing statements.
- Use rustfmt-style width heuristics. Multiline argument lists use one argument per
  line with trailing commas where the grammar permits them. Break long chains before
  dots and binary expressions before operators. Width is a target; preserved comments,
  strings, and identifiers may exceed it.
- Follow rustfmt's multiline `where` convention: put `where` on its own line, indent
  each bound, and place the opening body brace on its own line after the bounds. This
  is an exception to the general same-line opening-brace policy.
- Formatting directives must be standalone line comments. Support nested disabled
  regions: `off` increments depth and `on` decrements it; formatting resumes at zero.
  Reject an `on` at depth zero without changing that file. Unclosed disabled regions
  extend to EOF. Preserve disabled regions exactly; syntax errors within them still
  prevent formatting.
- Preserve the existing LF/CRLF convention; normalize mixed endings to the first
  encountered convention. Remove trailing whitespace outside disabled regions and
  ensure one final newline unless EOF lies inside a disabled region. Use LF when
  the input has no existing newline. Literal/comment preservation and exact disabled
  regions take precedence over whitespace normalization within their contents.
- Before returning edits or writing a file, reparse the output and verify preserved
  program structure and documentation attachment. Verification failure leaves that
  file unchanged and reports an error. Test idempotence separately.
- Bare `compose fmt` requires a package. Explicit files/directories work outside a
  package. Directory scans skip nested packages, hidden directories, `target`,
  `build`, `dist`, and `generated`; do not automatically follow directory symlinks
  or junctions. Explicit paths can select excluded files. Deduplicate input files.
- Configure width as `[format] max_width = 100` in `compose.toml`; expose
  `--max-width` for invocation overrides. Accept multiple explicit paths,
  `--check`, and `--stdin` with optional `--stdin-filepath`.
- File inputs are formatted in place. Stdin formatting writes source to stdout;
  `--stdin-filepath` selects configuration without reading or writing that file.
  Without that path, use current-package configuration or defaults. Diagnostics
  go to stderr. `--check` prints paths needing formatting and exits unsuccessfully;
  initially provide no diff output.
- Disabled regions can occur anywhere standalone comments are valid, including
  within argument lists and expressions. Preserve their contents exactly. If a
  disabled region prevents safe formatting of its enclosing construct, preserve
  that construct too. Nested directives continue to match by depth.

## Layout examples

Nonempty functions and classes expand; short literals and single-expression lambdas
may remain compact:

```compose
class Label {
    text: String,
}

fn identity(value: Int) -> Int {
    value
}

let increment = { value => value + 1 };
let label = Label { text: "hello" };
```

Lambdas with statements expand:

```compose
let increment = { value =>
    println(value);
    value + 1
};
```

Long calls and chains use vertical layouts:

```compose
emit(
    first_value,
    second_value,
    suffix: "done",
);

let result = source
    .transform()
    .collect();
```

The multiline `where` layout is the deliberate brace-style exception:

```compose
fn convert<T, U>(value: T) -> U
where
    T: Into<U>,
{
    value.into()
}
```

## Verified constraints

- The compiler parser already produces a lossless concrete syntax tree, preserving
  whitespace, comments, source text, and byte spans. Typed AST nodes wrap that tree.
- Tree-sitter is a tolerant editor grammar; its expression token groups are not
  the authoritative representation of Compose expressions.
- Newlines can affect parsing, including recognition of class literals. Preserving
  non-whitespace tokens alone does not prove preservation of program meaning.
- Documentation comment attachment is meaningful and must survive formatting.
- LSP formatting can use unsaved document overlays and existing UTF-16 position
  conversion without writing files itself.
- `compose.toml` currently acts only as a package-boundary marker. The formatter
  setting introduces manifest content parsing; existing empty manifests must
  continue to work.
- Existing project discovery validates package ownership and enumerates targets,
  not arbitrary formatter inputs. Recursive formatter discovery needs the settled
  exclusions and nested-package skipping without invoking compiler package validation.
- Strings can contain physical newlines. Literal spelling preservation includes
  internal indentation and line endings, even when they differ from surrounding text.

## Acceptance and implementation boundaries

- Shared formatter output is identical through CLI and LSP for the same source
  and resolved configuration. LSP uses unsaved buffer text and returns edits;
  it does not write source files directly.
- All currently supported compiler syntax is in scope, without resolver or type
  checking requirements. Unspecified ordinary layouts follow the rustfmt baseline;
  Compose-specific forms follow their analogous forms and the examples above.
- Regression coverage includes comment/documentation attachment, newline-sensitive
  parsing, all syntax families, width wrapping, nested/unclosed/invalid directives,
  disabled portions of constructs, LF/CRLF, Unicode LSP edits, CLI discovery and
  partial failure, config precedence, stdin, and check mode.
- Formatting twice must yield identical text. No-op formatting must produce no edits
  or disk writes. Malformed source and rejected directives leave the file unchanged.
- Selection formatting, on-type formatting, import organization, syntax repair,
  comment reflow, additional style settings, and diff output are outside this version.

The implementation uses a document algebra for layout and compares reparsed CST
structure with whitespace and separator commas excluded. Literal/comment text,
line-comment placement, and documentation ownership remain part of verification.
LSP formatting returns a whole-document edit, or no edits when unchanged. Disabled
regions preserve full source lines; if they split an expression/list, preserve its
enclosing statement or construct while continuing to format unaffected siblings.

Verification: the combined `compose-syntax`, `compose-format`, `compose-cli`, and
`compose-lsp` test suites pass. The formatter passes strict Clippy, the CLI passes
its lint run, and modified Rust files pass rustfmt checks. The broader LSP Clippy
run has existing denied lints (`collapsible_if`, `match_like_matches_macro`, and
`unwrap_used`); it completes when those existing lint categories are allowed.

The formatter regression suite also exposed a parser panic for unsupported map
destructuring assignment; that path now emits a lossless syntax error and leaves
following declarations available for recovery.

Rustfmt baseline reference: https://rust-lang.github.io/rustfmt/
