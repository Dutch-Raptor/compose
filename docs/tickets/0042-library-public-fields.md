# T-0042: `Library` publishes its invariant-bearing state as public fields

Status: open

Severity: high. Standards: invariant ownership (checks 1, 2, 6); layers and contracts (consumers
rely on internals).

`Library` (`compose-library/src/lib.rs:52-60`) keeps four correlated indexes: the runtime global
scope, the checked `TypeInfoRegistry`, `type_owners` (which drives the orphan rule), and
`implementation_scopes` (keyed by registry `ImplementationId`). `define_native_type`,
`define_native_function`, `define_native_interface`, and `register_native_implementation`
(`lib.rs:112-138`, `compose-library/src/interfaces.rs:441-477`) exist to update them together, but
`global` and `type_info` are `pub`. Anyone holding `&mut Library` can call
`library.type_info.register_type(..)` or `library.global.scope_mut().define(..)` and create a
checked declaration with no runtime binding or owner, or a runtime name the checker never sees.
Consumers read the fields directly: `compose-types/src/check.rs:2714`,
`compose-types/tests/ast.rs:1728, 1748`, `compose-library/src/foundations/type_info.rs:143-160`.

Fix sketch: make both fields private; expose `type_info(&self) -> &TypeInfoRegistry` and a
read-only view of global names; keep every mutation behind the `define_*`/`register_*`
operations; add a compile-fail doctest paired with the accessor.
