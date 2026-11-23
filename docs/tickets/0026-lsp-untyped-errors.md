# T-0026: Language server and CLI errors are untyped strings

Status: open

Severity: medium. Standards: layers and contracts (each layer defines its own error types and
translates lower-layer errors at its seam).

- `compose-lsp/src/lib.rs:30` defines `Result<T>` over `Box<dyn Error + Send + Sync>`, which the
  public `serve` returns (`lib.rs:237-255`).
- Formatting failures, invalid rename names, and missing client capabilities are forced into
  `serde_json::Error` via `serde::de::Error::custom` (`lib.rs:476, 481, 496-498, 505, 507-509`).
- The response error code is chosen by `if request.method == "textDocument/formatting" { -32803 }`
  (`lib.rs:451-461`), a magic number for `RequestFailed`, and formatting parameter errors are
  special-cased so that test still works (`lib.rs:347-356`).
- `compose-cli/src/error.rs:14` and `compose-cli/src/lsp.rs:16-20` flatten server failures into
  `CliError::Lsp(String)`.

The kind of failure is lost and guessed back from the method name; every new request that can
fail for semantic reasons needs an edit to the central mapping, and hosts cannot tell an exit
before shutdown from a transport failure.

Fix sketch: handlers return a `RequestError { InvalidParams, RequestFailed(String) }` mapped to
protocol codes in one place; `serve` returns a typed `ServeError`.
