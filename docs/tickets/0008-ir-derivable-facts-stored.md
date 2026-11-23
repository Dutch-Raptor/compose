# T-0008: IR stores derivable facts and relies on the verifier to cross-check them

Status: open

Severity: medium. Standards: misuse resistance (enforcement ladder: rung 5 where rung 1 is
practical).

- `mir::Operation::impact` (`compose-ir/src/mir.rs:111-112`, `Impact` at `mir.rs:184-194`) is a
  stored field, but `compose-ir/src/verify.rs:1611-1641` computes the only valid `Impact` from
  `OperationKind` and rejects anything else.
- `hir::EvidencePlan::Parameter { target, interface }` (`compose-ir/src/hir.rs:362-366`) copies
  `function.evidence_parameters[index]`, and `verify.rs:1240-1250` checks the copy.

Every producer must compute these values correctly and every hand-built test must repeat them
(for example `compose-ir/tests/ir.rs:173,182`); a mistake is caught only if a verifier runs
(see T-0003).

Fix sketch: replace the stored field with `impl OperationKind { fn impact(&self) -> Impact }` and
drop the copied fields from `EvidencePlan::Parameter`, looking them up where needed (for
example in the printer).
