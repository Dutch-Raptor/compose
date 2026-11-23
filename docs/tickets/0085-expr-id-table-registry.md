# T-0085: `ExprIdTable` is keyed by span and reimplements an ID registry

Status: open

Severity: low-medium. Standards: layers and contracts (typed identifiers reuse compose-utils);
comments and documentation (documentation states the contract).

`compose-resolve/src/expr_id.rs:85-138` builds two `IndexMap`s plus an `IdAllocator`, while
`IdRegistry` (`compose-utils/src/id.rs:395-425`) already does the forward half. The table is keyed
by `Span`, so a wrapper node and the node it wraps share one `ExprId`, although the documentation
says the ID is "assigned to a syntax node"; this is the root cause of T-0069. The public raw
`ExprId::new(u64)` (`expr_id.rs:75`) is used by downstream tests. Callers fill the table
themselves (see T-0108).

Fix sketch: decide whether an `ExprId` identifies a node or a span and document it; extend
`IdRegistry` with reverse lookup (or use a dense ID and a `Vec`); keep raw construction behind a
named seam.
