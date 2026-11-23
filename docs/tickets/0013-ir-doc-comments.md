# T-0013: compose-ir documentation comments carry roadmap, a false indexing claim, and gaps

Status: open

Severity: low. Standards: comments and documentation (contracts only, no roadmap; describe the
contract the code enforces; document by role, not visibility).

- Roadmap and history in documentation comments: `compose-ir/src/emit.rs:14-16` ("HIR emission is
  added operation-by-operation once..."), `emit.rs:38-39` ("This is the first pass of HIR
  emission"), `compose-ir/src/emit/types.rs:19-23` ("cannot represent yet"),
  `compose-ir/src/emit/hir.rs:35` ("not implemented yet").
- `compose-ir/src/hir.rs:25` says class layouts are "indexed by their nominal declaration
  identity", but `NominalDeclarationId` is an opaque identity (`compose-ir/src/ids.rs:51-55`) and
  lookups scan linearly (`compose-ir/src/verify.rs:514-536`, `990`;
  `compose-ir/src/verify/dispatch.rs:23`). Interfaces work the same way.
- Undocumented MIR variants and fields: `compose-ir/src/mir.rs:125-155` (`OperationKind`),
  `159-171` (`CallTarget`), `186-194` (`Impact`), `198-207` (`Terminator`); and
  `compose-ir/src/monomorphise.rs:279-286`.

Fix sketch: move roadmap text to plans or tickets, correct the layout claim (or index layouts and
interfaces by a dense IR identity), and document the MIR items.
