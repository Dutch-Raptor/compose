# T-0107: `DiagnosticKind` is a lossy parallel of `DiagnosticPayload` used only by tests

Status: open

Severity: low. Standards: proportionality (parallel structure that does not earn its keep).

`DiagnosticKind` (`compose-types/src/model.rs:91-112, 195-207`) mirrors the payload but merges
distinct failures (`MissingImplementation` maps to `Mismatch`), so it classifies less precisely
than matching on the payload. Only `tests/inference.rs` uses it, and the README still recommends
it.

Fix sketch: remove it and match on `payload` with `matches!`, or add a distinct
`MissingImplementation` variant if a consumer needs one.
