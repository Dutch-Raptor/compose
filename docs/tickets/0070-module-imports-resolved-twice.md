# T-0070: Module-level imports are resolved twice, so each failure is diagnosed twice

Status: open

Severity: medium. Standards: layers and contracts (one decision, one owner); testing (tests assert
`any` where the contract is "exactly one").

`ProgramIndex::resolve_import_frontier` (`compose-resolve/src/resolver/program.rs:962-990,
1044-1063`) links module-level `use` declarations, and `NameResolver::resolve_imports`
(`program.rs:530-622`) runs a second fixed-point loop over the same declarations for module roots
(`program.rs:475-483` → `resolve_code` → `resolver.rs:887`). Index diagnostics are copied into the
sink at `program.rs:323-327`. `use missing;` or `use y as x; use x as y;` at module level gets the
link diagnostic and a second "unresolved block import or alias cycle", which wrongly says "block";
private and not-a-module failures are also reported once per path (`program.rs:978` and `602`).
Tests only assert `!is_valid()` or `.any(..)` (`compose-types/tests/program.rs:320-331`), and the
two copies of the import algorithm must agree on ambiguity, alias, and visibility rules.

Fix sketch: let `resolve_imports` skip module-root imports and bind only the routes `ProgramIndex`
already linked, giving import resolution one owner; add a test that a missing import yields
exactly one diagnostic.
