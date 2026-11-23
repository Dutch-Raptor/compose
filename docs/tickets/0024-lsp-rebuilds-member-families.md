# T-0024: Rename and hover rebuild interface-member relationships from compose-types storage

Status: open

Severity: high. Standards: layers and contracts (contracts; information hiding at seams; typed
identifiers).

`rename_family` (`compose-lsp/src/analysis.rs:582-629`) and `implementation_documentation`
(`analysis.rs:1017-1067`) reconstruct "which members form one interface-member family" and "which
implementation member was statically selected here" from `FileCheckResult` storage:
`report.declarations().implementation_members()` (a `BTreeMap<(ImplementationId, String),
FunctionId>`), `.implementations().get(index.index())` (treating `ImplementationId` as a raw
vector position), `declared_members()`, and matches on `DeclaredType::App` versus
`compose_types::Type::App`. `enclosing_bounds` (`analysis.rs:66-102`) walks name to expression to
symbol to function to signature, and completion scans every expression type to find the receiver
(`analysis.rs:221-236`). The storage is exposed as `&Vec` and `&BTreeMap` in
`compose-types/src/check/report.rs:146-174`.

Any change to how `compose-types` stores implementations breaks rename and hover: change
amplification across the semantics-to-tools seam.

Fix sketch: add domain queries to `FileCheckResult` (for example
`interface_member_family(SymbolId)`, `implementation(ImplementationId)`,
`selected_implementation_member(expr, member)`, `bounds_in_scope(offset)`) and make the storage
accessors private.
