# T-0018: HIR emission has parallel lowering paths for types, parameters, and discovery

Status: open

Severity: medium. Standards: proportionality (parallel structures that should be one mechanism).

- `TypeLowerer::lower` (`compose-ir/src/emit/types.rs:122-172`) and `lower_declared`
  (`180-230`) are line-for-line duplicates over `Type` and `DeclaredType`.
- `lower_mode` is defined twice (`emit/types.rs:255-261`, `compose-ir/src/emit/hir.rs:1369-1375`).
- `emit_function_parameters` (`emit/hir.rs:420-470`) and the lambda's `emit_parameters`
  (`compose-ir/src/emit/hir/lambda.rs:119-169`) are near-identical.
- `source_functions`/`collect_functions` (`emit/hir.rs:229-286`) parallel
  `source_lambdas`/`collect_lambdas` (`lambda.rs:14-49`).

Much of this follows from `compose-types` having two type representations (`Type` and
`DeclaredType`): each new type form needs two matching edits.

Fix sketch: one generic parameter-emission helper and one discovery walk; in `compose-types`,
give both type representations a shared view so `TypeLowerer` needs a single `lower`. Discovery
may disappear entirely with T-0005.
