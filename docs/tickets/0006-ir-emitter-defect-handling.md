# T-0006: HIR emitter reports defects as ordinary errors, placeholders, or unnamed panics

Status: open

Severity: medium-high. Standards: misuse resistance (defects and diagnostics, masking a defect,
assertion messages).

- `emit::Error` (`compose-ir/src/emit/hir.rs:29-39`) mixes `MissingFact` (a checker bug) and
  `Invalid` (the emitter produced invalid HIR) with `Unsupported`. `emit::types::TypeError`
  (`compose-ir/src/emit/types.rs:14-24`) mixes defects (`MissingParameter`, `RecoveryType`) with
  `Projection`, a valid construct that is merely unsupported. That also breaks the
  `compose-ir/tests/README.md` rule that unsupported-feature tests match `Error::Unsupported`.
- The same missing-fact condition returns `Err` in some functions and panics in others
  (`emit/hir.rs:214, 357, 1172`; `emit/hir/dispatch.rs:48, 59-64, 118, 139, 166, 170, 252, 271`;
  `emit/hir/externals.rs:28, 42`). `MissingFact` sometimes carries `Span::detached()`
  (`emit/hir.rs:160`, `emit/hir/evidence.rs:365`).
- Placeholders stand in for lookups that should not fail: binder name `"T"`
  (`compose-ir/src/emit.rs:57`), module name `"root"` (`emit/hir.rs:366`), file `"<detached>"`
  (`emit/hir.rs:1361-1364`, although the field is already `Option<SourceId>`), dropped capture
  names (`emit/hir/lambda.rs:92`), and `"lambda@detached"` (`lambda.rs:101-104`).
- Assertion messages name the looked-up object rather than the invariant
  (`emit/hir/dispatch.rs:48, 51, 59, 60, 64, 118, 139, 166, 170, 271`; `emit/hir/externals.rs:28`).
  `emit/hir.rs:1205` has an `assert_eq!` with no message, and `dispatch.rs:196` indexes a map
  that panics without one.

A host cannot tell "Compose has a bug" from "not implemented yet", and could present a checker
defect as a soft unsupported-feature message.

Fix sketch: reduce `emit::Error` to `Unsupported { span, construct }` and map `Projection` to it;
turn missing facts, unregistered binders, recovery types, and post-emission verifier failures
into panics whose messages state the invariant (for example "checked program has a type for
every emitted expression"); replace each placeholder with `expect` or `None`. Much of this
disappears with T-0005.
