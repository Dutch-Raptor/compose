# T-0011: The "stable" IR printer is derived `Debug` output and omits much of the IR

Status: open

Severity: low-medium. Standards: comments and documentation (never promise behavior the code does
not provide). `docs/typed-ir-plan.md` requires a stable, human-readable printer for every
persistent IR.

`compose-ir/src/print.rs:5-6, 12-13` promises a deterministic view for golden tests, but
`print.rs:26-44` and `75-80` print types, externals, implementations, interfaces, binders, and
nodes with `{:?}`, and the printer omits function locals, parameters, type and evidence
parameters, sources, MIR places, parameters, and vtables. No golden fixtures exist.

Renaming any Rust field changes the "stable" text, and the printed-form round-trip check in
`compose-ir/tests/support/mod.rs:36-40` cannot catch differences in the omitted facts.

Fix sketch: define an explicit textual syntax for every node and terminator, print all
function-level tables, and add golden files. Until then, correct the documentation comment.
