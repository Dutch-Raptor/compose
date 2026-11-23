# T-0005: HIR emission rebuilds identity from spans because `CheckedProgram` lacks complete facts

Status: open

Severity: high. Standards: layers and contracts (fix the abstraction when a consumer needs
internals); compiler phases; CONTEXT.md "Source provenance" (_Avoid_: span-keyed type).
`docs/typed-ir-plan.md` says `CheckedProgram` exposes only total semantic facts.

`compose-types/src/checked.rs:24-47` exposes only `call()`, `graph()`, `report()`, and
`into_parts()`, so the emitter works through the recovering `FileCheckResult` and identifies
expressions by source span:

- Span lookups for every expression: `compose-ir/src/emit/hir.rs:1333-1342`, `244-246`, `326`;
  `compose-ir/src/emit/hir/lambda.rs:36-39`.
- Functions and lambdas found by walking syntax trees (`emit/hir.rs:229-286`, `lambda.rs:14-49`);
  a lambda's typing found by scanning every body (`lambda.rs:56-61`).
- `checked.report()` used throughout: `compose-ir/src/emit.rs:50`, `emit/hir.rs:106, 230`, and
  the `emit/hir/dispatch.rs` helpers.
- The result is 35 `Error::MissingFact` paths (29 in `emit/hir.rs`, 5 in `lambda.rs`, 1 in
  `evidence.rs`).
- A silent workaround: `emit/hir.rs:1153-1159` forges `FieldId::from_symbol(canonical)` when the
  resolver's checked `field_id` returns `None`, although `compose-typeinfo/src/ids.rs:98-103`
  says to prefer the checked conversion. A wrong symbol then surfaces later as a missing class
  layout instead of failing where it was detected.

A span collision or span change would bind the wrong fact silently, and every fact access needs
a presence check that a complete checked program should make unnecessary.

Fix sketch: extend `CheckedProgram` with complete, ID-keyed views (the bodies and lambdas to emit
by `ExprId` with their typing, the `FieldId` of each member access, per-node expression IDs) and
have the emitter traverse those. Lookups then return values rather than `Option`, and the
`from_symbol` fallback goes away.
