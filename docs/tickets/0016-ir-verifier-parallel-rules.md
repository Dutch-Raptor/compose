# T-0016: IR verifier duplicates call-argument and type-equality rules, which already disagree

Status: open

Severity: medium. Standards: proportionality (duplication that should be one mechanism); layers
and contracts (change amplification).

- HIR call arguments are checked in four places: `HirCallVerifier::generic_signature`
  (`compose-ir/src/verify.rs:548-609`), `::argument` (`612-649`), `::signature` (`652-673`), and an
  inline copy for direct calls (`876-946`). The direct-call copy accepts `Default` only when
  `parameter.default.is_some()` and skips `type_exists`; `generic_signature` accepts `Default`
  for any `OptionalNamed` parameter (`verify.rs:579` versus `896`).
- MIR repeats the pattern: `MirCallVerifier::argument` and `::signature` (`verify.rs:1507-1570`)
  plus the direct-call path (`1752-1774`).
- Two structural "equal under substitution" implementations exist: `require_substituted_type`'s
  `equal` (`verify.rs:103-186`) and `compose-ir/src/verify/evidence.rs:35-104`.
- Closure type construction (`verify.rs:1168-1181`, `1812-1825`) and literal kind checks
  (`728-755`, `1672-1699`) are duplicated between HIR and MIR.

A rule change, such as a new parameter mode, must be made consistently in up to six places, and
they already disagree on defaults.

Fix sketch: one `verify_call_slots(parameters, arguments, substitution, default_policy)` over a
generic `CallArgument<V>` (unifying `hir::CallArgument` and `mir::CallArgument`,
`compose-ir/src/hir.rs:342-349` and `compose-ir/src/mir.rs:175-182`), and a single
substitution-aware type equality in `verify/evidence.rs`.
