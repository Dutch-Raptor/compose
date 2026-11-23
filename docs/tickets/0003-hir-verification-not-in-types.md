# T-0003: Verified HIR is indistinguishable from unverified HIR

Status: open

Severity: high. Standards: invariant ownership (check 5); misuse resistance (enforcement ladder,
rung 6 without a reason).

`compose-ir/src/lib.rs:6-7` asks adapters to run `verify::verify_hir` whenever they construct or
transform IR, but nothing in the types records that verification happened. `hir::Program`
(`compose-ir/src/hir.rs:19-37`) has all-public fields and derives `Default` and `Deserialize`;
`verify_hir(&Program) -> Result<(), Error>` (`compose-ir/src/verify.rs:268`) leaves no trace;
`emit` (`compose-ir/src/emit/hir.rs:140-141`) verifies and then returns the plain `Program`.
`compose-ir/src/types.rs:167-168` repeats the obligation for deserialized tables, and the test
fixture in `compose-ir/tests/support/mod.rs:27,30` verifies again because the type cannot say it
already happened. `mir::Program` and `verify_mir` have the same shape.

A MIR lowerer or interpreter written against `hir::Program` compiles on emitted, deserialized,
or hand-edited IR alike, and any edit after emission silently invalidates the earlier check.

Fix sketch: introduce `VerifiedHir` (and `VerifiedMir`) with read-only access, constructible only
through `verify_hir(Program) -> Result<VerifiedHir, Error>`; have `emit` return it and give
transforms an explicit `into_unverified()`. Consumers take the verified type.
