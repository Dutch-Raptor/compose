# T-0090: Calls whose callee type is not yet known get no `NormalizedCall`, but lowering expects one for every valid call

Status: open

Severity: high. Standards: compiler phases (a fact has a producer for every consumer); misuse
resistance (a defect masked by `if let Some`).

The call plan is built once, right after the callee is checked, and `CallPlan::new`
(`compose-types/src/body/calls.rs:189-203`) matches only when `solver.head(callee)` is already
`Ty::Fn`. A method call whose receiver is still being inferred (a deferred member obligation, ADR
0012) gets a fresh variable as its callee type (`body/members.rs:100-119`), as does a call through a
local whose function type is fixed later. `CallPlan.callable` is then `None` and no
`NormalizedCall` is recorded (`body/calls.rs:66-71`), yet the obligation can settle later and leave
the program valid. `checked/calls.rs:1, 69-120` is documented as "Total callable decisions" but
iterates only the normalized calls, and `compose-ir/src/emit/hir.rs:1172` does
`self.checked.call(call_id).expect("normalized checked call")`, so emission panics.

Example: `let f = |s| s.len(); f("abc")`. No test takes a deferred-receiver method call through
lowering. The producer gap is confirmed; the panic is plausible.

Fix sketch: make normalization part of settlement (record a pending normalization and complete it
when the obligation resolves or at `finish`, or compute it from the final callee type); assert that
a valid body has a normalized call for every call; state the completeness guarantee on
`NormalizedCall` and `CheckedProgram::call`; add a contract test that lowers a deferred method call.
