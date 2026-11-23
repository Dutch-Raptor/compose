# T-0047: `DiagnosticPolicy` suppresses warnings by free-form string

Status: open

Severity: medium. Standards: misuse resistance (enforcement ladder: rung 1 available); typed
identifiers.

`DiagnosticPolicy::suppressed_warnings` is a public `Vec<String>` compared with `code.code`
(`compose-library/src/diag.rs:300-315`), used as
`world.policy.suppressed_warnings.push("W0002".into())` (`compose-types/tests/ast.rs:1825`).
`ErrorCode` has public fields (`compose-error-codes/src/lib.rs:12-22`), so codes can be forged. A
typo or a renamed code silently suppresses nothing, and an error code can be listed although
errors are never suppressed.

Fix sketch: store `&'static ErrorCode` or a warning-only newtype minted by the catalog; make
`ErrorCode` fields private (or the type `#[non_exhaustive]`) so only the generated catalog
creates codes; have hosts parse user strings through `compose_error_codes::lookup` and report
unknown codes.
