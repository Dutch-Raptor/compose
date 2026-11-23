# T-0038: Highlighting entry point and wire format are repeated per host

Status: open

Severity: low. Standards: proportionality (logic duplicated between hosts that belongs in a lower
layer).

`Source::from_string("highlight.cmps", text)` exists only to call `highlight` in
`compose-cli/src/highlight.rs:42`, `compose-wasm/src/lib.rs:93`, and `compose-doc/src/html.rs:18`.
The CLI (`compose-cli/src/highlight.rs:51-64`: objects with byte ranges) and the WebAssembly host
(`compose-wasm/src/lib.rs:88-107`: arrays with UTF-16 ranges) serialize the same data in two
shapes.

Fix sketch: add `compose_syntax::highlight_text(&str)` and one shared serialized form.
