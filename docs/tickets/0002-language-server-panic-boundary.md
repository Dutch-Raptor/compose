# T-0002: Language server hosts have no panic boundary

Status: open

[Misuse resistance](../standards/misuse-resistance.md#host-request-boundaries) asks long-lived
hosts to catch defects at a documented request boundary, report them visibly, and discard state
the failed request may have corrupted. `compose-lsp` has no such boundary: `Session::handle` and
`serve` in `compose-lsp/src/lib.rs` dispatch requests and notifications directly, so a defect
that panics while handling one message ends the `compose lsp` server started by `compose-cli`
and the playground session in `compose-wasm`.

Constraints the fix must respect:

- `[profile.release]` sets `panic = "abort"`, so `catch_unwind` cannot catch anything in release
  builds. A Rust-side boundary needs the language server binary built with unwinding.
- WebAssembly builds abort on panic regardless of profile, so the playground's boundary belongs
  in the JavaScript host: detect the failed worker, report the defect, and restart the session.

Fix sketch: document `Session::handle` as the request boundary; catch panics there in unwinding
builds, answer the request with an internal error, send a `window/showMessage` notification,
log the backtrace, and rebuild the analysis state the message touched. Add the matching
restart path in the playground host.
