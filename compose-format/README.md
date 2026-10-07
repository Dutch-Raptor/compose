# Compose formatting

The shared compiler-CST formatter provides one style for the CLI and LSP. It does
not resolve modules or check types. It reparses its output and verifies program
structure, literal spelling, comment placement, and documentation attachment before
returning formatted text.

## Library API

Call `format` with source text and an `Options` value. The function returns new
text and leaves persistence to the caller:

```rust
use compose_format::{Options, format};

let formatted = format("fn main(){ println(\"hello\"); }", Options::default())?;
assert!(formatted.contains("fn main()"));
# Ok::<(), compose_format::Error>(())
```

## CLI

```sh
compose fmt                         # all sources in the current package
compose fmt file.cmps directory/     # explicit inputs, also outside a package
compose fmt --check                  # CI: never write; report unformatted paths
compose fmt --max-width 80
compose fmt --stdin --stdin-filepath path/to/file.cmps
```

Bare `compose fmt` searches upwards for the nearest `compose.toml` and formats all
`.cmps` files in that package, including files outside the declared module graph.
Directory scans exclude nested packages, hidden directories, `target`, `build`,
`dist`, and `generated`, and do not follow directory symlinks or junctions.
Explicit paths can select excluded sources. Repeated inputs are deduplicated.

File inputs are updated in place only when changed. Stdin writes formatted source
to stdout; `--stdin-filepath` selects configuration without loading or writing that
file. With no filepath, stdin uses current-package configuration or defaults.
Diagnostics go to stderr. Exit status is zero on success and nonzero on errors or
check-mode differences. Valid files still format when another input fails.

## Style and configuration

Rustfmt is the layout baseline: four spaces, same-line braces except multiline
`where` clauses, expanded nonempty function/class bodies, compact short lambdas and
class literals, and vertical long lists with trailing commas. Long chains and binary
expressions break before dots/operators. Declarations and imports retain their order.

The only style setting is line width, defaulting to 100:

```toml
[format]
max_width = 100
```

An empty `compose.toml` still works. Other manifest sections are left to their
consumers; unknown formatter settings and invalid widths produce errors.
`--max-width` overrides the project width for that CLI invocation. The LSP reads
the same project setting and uses four spaces regardless of editor indentation
preferences. Width is a target: preserved comments, strings, and identifiers can
exceed it.

Comment text and literal spelling, including multiline interiors, remain exact.
Whitespace outside tokens is normalized, retaining at most one existing blank
line between ordinary constructs. Existing LF/CRLF is preserved; mixed endings
use the first encountered convention outside preserved token interiors. Source
with no newline uses LF. Documents end with one newline except protected EOF text.

## Disabled formatting regions

Standalone line comments control disabled regions:

```compose
// fmt: off
let  deliberately_arranged = 1;
// fmt: off
let  nested = 2;
// fmt: on
// fmt: on
```

Each `off` opens a region; each `on` closes one. Formatting resumes at depth zero.
An unopened `on` rejects that file; unclosed regions extend to EOF. Strings, block
comments, and trailing line comments are not directives. Protected text stays exact.
Unaffected statements before and after a protected region still format. When a
directive splits an expression or list, preserve the complete enclosing statement
and its full source lines. If that would cross a containing delimiter, widen to
the enclosing construct instead.

Syntax errors, including those inside disabled regions, prevent formatting that
file. Type errors do not. Selection/on-type formatting, import organization, syntax
repair, comment reflow, and diff output are not implemented.

See the [design contract](../docs/formatter-design.md) and
[engine decision](../docs/adr/0024-formatter-uses-the-compiler-syntax-tree.md).
