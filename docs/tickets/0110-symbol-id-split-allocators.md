# T-0110: The `SymbolId` space is split between two allocators by a numeric convention spread across crates

Status: open

Severity: medium. Standards: layers and contracts (typed identifiers: extend the shared helper);
invariant ownership.

`SymbolId` is documented as "a resolved source symbol" (`compose-typeinfo/src/ids.rs:52-58`), but
`SymbolId::fresh()` (`ids.rs:190-195`) mints native IDs from a process-global allocator starting at
`1 << 63`, while the resolver allocates from 1 (`compose-resolve/src/resolver/state.rs:57-60`) and
inserts the native IDs into its own table (`compose-resolve/src/resolver.rs:164-178`). Native IDs
are minted in `compose-library/src/foundations/type_info.rs:24, 98`,
`compose-library/src/interfaces.rs:493-497`, `compose-macros/src/func.rs:142` (generated code), and
`compose-typeinfo/src/semantic.rs:757, 797-799`, and consumed in
`compose-types/src/check/library.rs:72-74, 94-96`. Disjointness rests on comments; the resolver's
allocator does not know the upper half is reserved, `SymbolId::new` is public and unchecked, and
process-global identities cut against the CONTEXT.md session definition. The collision risk is
theoretical.

Fix sketch: represent native and source identities distinctly (a `SymbolId` enum or a separate
`NativeSymbolId`), or allocate native IDs through a `Library`-owned registry that the resolver
imports explicitly; put the partition in one compose-utils helper. See T-0071 for the unchecked
role conversions.
