# T-0079: `compile_fail` doctests in typeinfo, resolve, and types have no compiling counterparts

Status: open

Severity: low. Standards: testing (a `compile_fail` test is paired with a compiling one);
invariant ownership.

`compose-typeinfo/src/ids.rs:88-93, 114-119, 170-175, 177-182` and
`compose-resolve/src/symbol.rs:82-89` would also pass if the accessor or path they use were
misspelled or removed. The same holds in compose-types for `diagnostics.rs:16-21` (indexing
`Diagnostics` with a `TyVarId`), `model.rs:118-121` (a `Mismatch` missing `actual`), and
`solver.rs:619-627` (`declare` with a `SymbolId`). `compose-resolve/src/resolver/result.rs:16-33`
and `compose-types/src/solver.rs:94-111` pair them correctly.

Fix sketch: add a compiling example of the same accessors next to each one.
