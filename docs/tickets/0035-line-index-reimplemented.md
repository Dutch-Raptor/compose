# T-0035: Line-start and UTF-16 offset conversion is implemented four times

Status: open

Severity: medium. Standards: proportionality (bespoke reimplementation of an existing abstraction).

- `compose-doc/src/diag.rs:352-354` copies `compose_syntax::source::line_starts`
  (`compose-syntax/src/source.rs:112`), although `Source::line_starts()` is public
  (`source.rs:90`).
- `compose-lsp/src/tokens.rs:120-131` defines its own `LineIndex`.
- `compose-lsp/src/positions.rs:5-40` rescans the text from the start on every call, although each
  `Document` holds a `Source` with precomputed line starts.
- `compose-wasm/src/lib.rs:110-136` defines `Utf16Offsets`.

Fix sketch: give `compose-syntax`'s `Source` (or `compose-utils`) one line index with UTF-8 to
UTF-16 conversion, and use it from the language server, the WebAssembly host, and
`compose-doc`.
