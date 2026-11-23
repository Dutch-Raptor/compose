# T-0092: Downstream crates rebuild missing domain queries by scanning `FileDeclarations` internals

Status: open

Severity: high. Standards: layers and contracts (consumers use only the contract; information
leakage; fix the abstraction, not the consumer).

`compose-types/src/check/report.rs:146-194` exposes raw indexes (`&Vec<Member>`,
`&Vec<ClassLayout>`, `&HashMap`, `&BTreeMap<Span, ImplementationId>`,
`&BTreeMap<(ImplementationId, String), FunctionId>`), and member lookup by symbol is linear inside
the crate too (`body/members.rs:310-315, 536-557`; `check/selections.rs:49-51`). Consumers rebuild
the missing queries:

- `compose-ir/src/emit/hir/dispatch.rs:60` finds a member with
  `declared_members().iter().find(|m| m.symbol == *method)`.
- `dispatch.rs:61-64` recomputes which bound is the receiver witness, which
  `compose-types/src/checked/calls.rs:197-200` also computes.
- `dispatch.rs:104-108` decides "native implementation" by scanning `implementation_sources()`.
- `dispatch.rs:115-121` looks up overrides with a cloned `String` key.
- `compose-lsp/src/analysis.rs:586-622` (`rename_family`), `1024`, `1059`.

Changing the representation (for example T-0097) forces edits in compose-ir and compose-lsp.

Fix sketch: domain queries on `FileDeclarations`, with the raw maps made private:
`member(FunctionId) -> Option<&Member>`, `implementation_origin(ImplementationId)`,
`override_for(ImplementationId, FunctionId) -> Option<FunctionId>`, and a per-method
receiver-witness slot on `InterfaceLayout`; return slices or iterators.
