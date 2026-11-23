# T-0076: compose-project reports user mistakes as untyped `std::io::Error` strings

Status: open

Severity: medium. Standards: layers and contracts (each layer defines its own error types);
misuse resistance (diagnostics for user mistakes).

Discovery returns `io::Error::other("nested Compose packages are not allowed")`, "competing example
target definitions", and the boundary escape as I/O errors
(`compose-project/src/discovery.rs:105, 111-113, 137-141, 156-159, 205-207`; `graph.rs:142`). Hosts
cannot tell an I/O failure from a project-structure mistake, the errors have no span or code, and
tests can only assert `is_err()` (`compose-project/tests/project.rs:107-108, 118-119`). The same
kind of mistake inside the graph is a `ProjectDiagnostic` ("competing file definitions",
`graph.rs:313-318`).

Fix sketch: a `ProjectError` enum (`Io`, `NestedPackage { at }`, `EscapesBoundary { path }`,
`CompetingExamples { name }`, ...) with a test per variant.
