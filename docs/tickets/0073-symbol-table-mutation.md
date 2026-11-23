# T-0073: `SymbolTable`, `Symbol`, and `Scope` allow invariant-breaking mutation, and their fallbacks mask defects

Status: open

Severity: medium. Standards: invariant ownership (mutation paths); misuse resistance (masking a
defect).

- `SymbolTable::insert` (`compose-resolve/src/symbol.rs:234-236`) is public and uses `or_insert`: on
  an ID collision it keeps the old record and returns a `&mut` to it, so callers
  (`compose-resolve/src/resolver.rs:233, 304`) decorate the wrong symbol. The returned `&mut Symbol`
  can also change `symbol_id` and desynchronize the map key.
- `symbol_kind`, `symbol_id`, and `alias_of` are public fields (`symbol.rs:252-271`), while the
  invariant "a type parameter is a `Type`" is enforced only through `with_kind`
  (`symbol.rs:313-318`); assigning `symbol_kind` bypasses it. Tests rely on that
  (`symbol.rs:577, 604`).
- `canonical` (`symbol.rs:213-223`) caps alias walking at the table size and returns an arbitrary ID
  on a cycle, although linking already rejects cycles (`resolver/program.rs:984-986`).
- `Scope` is documented as immutable (`compose-resolve/src/scope.rs:55`) but `pub fn bind`
  (`scope.rs:104-107`) mutates it.
- `unwrap_or(&0)` on a balanced stack (`compose-resolve/src/resolver/state.rs:422, 438`).

Fix sketch: make `insert` crate-private and assert the ID is absent; make the `Symbol` fields
private behind accessors and builder methods; have `canonical` assert there is no cycle; make
`Scope::bind` `pub(crate)`; replace the `unwrap_or` with an invariant `expect`.
