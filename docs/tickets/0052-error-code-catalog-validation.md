# T-0052: The error-code build script does not validate the catalog

Status: open

Severity: low. Standards: misuse resistance (fail early and loudly).

`compose-error-codes/build.rs:62-68` takes whatever precedes the first `_` in a file name as the
code and generates `lookup` match arms from it (`92-95`). Two files sharing a code produce
duplicate arms, which `cargo build` reports only as an unreachable-pattern warning while `lookup`
silently returns the first entry. The code format (`[EW]\d{4}`) and its agreement with the
`errors/` or `warnings/` directory are unchecked, and Markdown containing `*/` would break the
generated `/** ... */` documentation (`73-75`).

Fix sketch: collect codes into a set and `panic!` in `build.rs` on duplicates, malformed codes,
or directory mismatches; emit documentation with `#[doc = "..."]`.
