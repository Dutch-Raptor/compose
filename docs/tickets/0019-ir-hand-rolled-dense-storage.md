# T-0019: compose-ir hand-rolls dense typed storage and interns types in quadratic time

Status: open

Severity: low-medium. Standards: layers and contracts (typed identifiers: extend the shared
`compose-utils` helper; keep raw conversion at the owning seam).

- The "push, then return `X::from_index(len)`" pattern recurs in `compose-ir/src/types.rs:180-186`,
  `compose-ir/src/source_map.rs:330-334`, `compose-ir/src/emit/hir.rs:55-79, 1059-1063, 1304-1331`,
  and `compose-ir/src/emit/hir/externals.rs:308-311`.
- `compose-ir/src/verify.rs` uses `x.index() >= v.len()` and `v[x.index()]` dozens of times (for
  example `360, 385, 759, 1048-1053, 1333`).
- `TypeTable::intern` scans linearly (`types.rs:181`) and `verify_types` is quadratic
  (`verify.rs:207-210`), although `compose-utils`' `IdRegistry` already hashes.

`compose-utils/src/id.rs` offers `DenseIdAllocator`, `ScopedIdStore` (domain-scoped, with
`push -> I`), and `IdRegistry`, but nothing serializable that IR tables can use, so each IR table
repeats the representation mechanics.

Fix sketch: add a serializable dense `IdVec<I, T>` (`push -> I`, `get(I)`, `iter`) to
`compose-utils`, or make `ScopedIdStore` fit, use it for the IR tables, and give `TypeTable` a
hash index.
