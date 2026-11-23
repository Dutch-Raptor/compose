# T-0111: `check_program` requires a whole `World` and documents an error that cannot occur

Status: open

Severity: medium. Standards: layers and contracts (small contracts; depth); domain vocabulary
(CONTEXT.md "World").

With a graph supplied, `check_program` (`compose-types/src/check.rs:2687-2697`, with
`CheckInput::load` at 2378-2397) takes sources from the graph and uses `world` only for `library()`
and `diagnostic_policy()` (2714, 2733), yet `compose-types/src/checked.rs:84-87` documents "a file
error if a source in `graph` cannot be loaded from `world`", which is unreachable. Callers write
unreachable error handling and fake host services: `EditorWorld`
(`compose-lsp/src/analysis.rs:20-155`) implements I/O that always fails, a fixed clock, and
`NoFiles` only to call the checker; also `compose-cli/src/check.rs:9-18` (possibly in-progress
work) and `compose-types/src/fixture.rs:51`. CONTEXT.md defines World as the single boundary for
sources and files, the library, program I/O, and time, yet project files flow through `Vfs`
(`Session::new`, `Project::for_entry`, `SourceStore::new`, `compose_format::options_for_path`), and
`World::files()` has no production caller.

Fix sketch: `check_program(&ModuleGraph, &Library, &DiagnosticPolicy) -> FileCheckResult`,
infallible, keeping `World` for execution; then update CONTEXT.md's World entry to say files
arrive through `Vfs`, or route `Vfs` through `World`.
