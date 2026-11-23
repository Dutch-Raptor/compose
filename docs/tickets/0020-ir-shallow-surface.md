# T-0020: compose-ir emission has shallow public surface and redundant bookkeeping

Status: open

Severity: low. Standards: proportionality (shallow layers, dead code); layers and contracts
(helpers earn their keep).

- `emit::Input` (`compose-ir/src/emit.rs:12-33`) only wraps `&CheckedProgram`, which already proves
  validity; every caller writes `Input::new(&checked)`.
- `TypeLowerer` is public (`emit.rs:10`) but used outside the emitter only by tests.
- `register_parameters` (`compose-ir/src/emit/types.rs:85-114`) is test-only
  (`compose-ir/tests/ir.rs:427-428`); it allocates a fresh owner per call and skips the
  slot-uniqueness assertion of `register_binder` (`emit/types.rs:47-77`), so the test covers a
  path production never uses.
- `TypeLowerer::table()` (`emit/types.rs:232-236`) is unused; `new()` duplicates `Default`;
  `emit::type_table` (`emit.rs:45-47`) is test-only.
- `BodyEmitter` writes `self.values.insert` in ten places (`compose-ir/src/emit/hir.rs:687, 726,
  746, 795, 846, 878, 902, 981, 1237, 1253`), but `emit_value` is only called from `emit_expr`
  (596), which always overwrites the entry (609); `expression(span)` is looked up twice per
  expression (595, 615).

Fix sketch: have `emit` take `&CheckedProgram`; make `TypeLowerer` `pub(crate)` and test it
through `emit` or `register_binder`; delete `register_parameters`, `table()`, and the
test-only helpers; keep the single insert in `emit_expr` and pass the `ExprId` into `emit_value`.
