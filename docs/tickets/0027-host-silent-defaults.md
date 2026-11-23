# T-0027: Hosts substitute defaults for impossible or misconfigured states

Status: open

Severity: medium. Standards: misuse resistance (masking a defect; fail early and loudly).

- `compose-wasm/src/lib.rs:81`: `serde_json::to_value(message).unwrap_or(Value::Null)`. Failing to
  serialize the server's own message is a defect, but the playground receives a `null` reply.
- `compose-site-server/src/main.rs:60-63`: an unparsable `PORT` silently binds port 8080.
- `compose-site-server/src/main.rs:153-155`: a missing `404.html` silently serves an empty 404 body.

Fix sketch: `expect` with an invariant message in the WebAssembly host so the panic hook reports
it; fail startup on an invalid `PORT`; verify `404.html` at startup.
