# T-0065: Formatter width is validated at runtime twice, and syntax errors lose their location

Status: open

Severity: low. Standards: misuse resistance (rung 5 where rung 1 is practical); layers and
contracts (errors translated at seams).

`Options::max_width` is a public `usize` rejected at runtime when zero
(`compose-format/src/lib.rs:11-13, 50-52`), and `compose-format/src/config.rs:330-336` repeats the
check. `Error::Syntax(String)` (`lib.rs:24, 54-56`) keeps only the first message and drops its
span and code, so the CLI and language server cannot point at the syntax error that stopped
formatting.

Fix sketch: make `max_width` a `NonZeroUsize`; carry the `SyntaxError` (or at least its span and
code) in `Error::Syntax`.
