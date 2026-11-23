# T-0010: IR verifier errors are strings, and rejection tests match message text

Status: open

Severity: low-medium. Standards: misuse resistance (enforcement ladder); testing (a contract test
changes only when the contract changes).

`verify::Error` is `{ pub path: String, pub message: String }` (`compose-ir/src/verify.rs:11-17`).
Rejection tests match message substrings: `compose-ir/tests/contracts.rs:106-111, 202-207`;
`compose-ir/tests/ir.rs:65, 151-155, 196-200, 595, 646`; and eight sites in
`compose-ir/tests/evidence.rs:282-465`.

Rewording a message breaks contract tests, while a corruption that fails for a different reason
with a similar phrase ("out of range" in `contracts.rs:110`) still passes. Consumers cannot branch
on the kind of failure.

Fix sketch: add a `#[non_exhaustive] enum VerifyErrorKind` (or stable codes) carried by the
error, and have tests match the kind.
