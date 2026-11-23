# T-0001: `compose-library` re-exports the whole codespan crate

Status: open

`compose-library/src/diag.rs` publishes `pub use compose_codespan_reporting;`, and
`compose-lsp/src/report.rs` reaches the vendored crate through it
(`compose_library::diag::compose_codespan_reporting::term::...`) for terminal colors and
rendering styles. The library's public interface therefore carries an entire third-party crate,
and the language server depends on codespan's types through a layer that is not presented as
their adapter. This is information leakage under
[Layers and contracts](../standards/layers-and-contracts.md#information-hiding-at-seams).

Fix sketch: decide whether `compose-library` is the diagnostics-rendering adapter. If it is,
expose the rendering options the language server needs in the library's own terms and drop the
crate re-export. If it is not, have `compose-lsp` depend on `compose-codespan-reporting`
directly, which the layer map allows for vendored crates, and drop the re-export.
