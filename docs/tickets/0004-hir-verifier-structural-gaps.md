# T-0004: HIR verifier skips region ownership, terminator placement, and single initialization

Status: open

Severity: high. Standards: invariant ownership (check 5). `docs/typed-ir-plan.md` Milestone 2
promises verification of region ownership and terminator placement.

The HIR contract says regions are "owned exclusively by this function" (`compose-ir/src/hir.rs:186`),
that `Break` and `Continue` act on the nearest loop (`hir.rs:378-381`), and that immutable locals
are not reassigned (`hir.rs:214`). The verifier does not enforce these:

- Regions are checked one at a time with no ownership tracking (`compose-ir/src/verify.rs:487-504`).
- `If` and `Loop` only range-check their regions (`verify.rs:1082-1133`).
- `Break`, `Continue`, and `Yield` are accepted in any region, and `Break(Some(v))` is never
  type-checked although a `Loop` must be `Unit` (`verify.rs:1266-1303`, `1126-1132`).
- `Initialize` has no once-per-local rule, so parameters, captures, and immutable locals can be
  initialized again (`verify.rs:764-782`).

Each of these passes `verify_hir`: a function entry region ending in `Break`; one region used as
the branch of two `If` nodes; `Loop { body: r0 }` placed inside `r0`, on which a backend recurses
forever; a second `Initialize` of an immutable local, bypassing the store-to-immutable check. The
test `verifier_distinguishes_initialization_from_reassignment` (`compose-ir/tests/ir.rs:111-200`)
covers only `Store`.

Fix sketch: walk the region tree from each entry and parameter default, requiring exactly one
owner per region and no cycles; carry loop depth so `Break` and `Continue` are accepted only in
loop bodies; accept `Yield` only in branch and default regions; reject `Break(Some)` until loop
values exist; allow one `Initialize` per non-parameter, non-capture local. Add a rejection test
for each rule.
