# T-0040: Tools crates carry shallow helpers, a redundant cache, and exported internals

Status: open

Severity: low. Standards: proportionality (shallow layers; dead surface); misuse resistance
(assertion messages).

- `send_diagnostics` (`compose-lsp/src/lib.rs:688-696`) returns `Result` but cannot fail, forcing
  `?` at five call sites; `parse` (`lib.rs:700-702`) only forwards to `serde_json::from_value`.
- `fixture_boundary` (`compose-test-support/src/lib.rs:26-33`) returns `io::Result` but never
  fails; `SourceMap::body_offset` (`lib.rs:341`) exists, yet the same expression is recomputed
  inline at `210`, `226`, and `239`.
- `SystemWorld` (`compose-cli/src/world.rs:15, 19, 81-102`) caches sources in a
  `Mutex<HashMap<FileId, Source>>` that duplicates its `SourceStore`; `lock().unwrap()` at `77`,
  `82`, and `96` carries no invariant message.
- `compose-doc/src/lib.rs:163` (`pub use markdown::*`) exports `Ir`, `ComposeBlock`, `OutputBlock`,
  and `OutputBlockDiags` (`compose-doc/src/markdown.rs:91, 129, 141, 153`), which no public
  function produces or accepts; `Config` has both public fields and a builder
  (`markdown.rs:16-23`).

Fix sketch: make the infallible helpers infallible and inline the forwarder; keep only the
`SourceStore` cache; make the `compose-doc` internals `pub(crate)` and the `Config` fields
private.
