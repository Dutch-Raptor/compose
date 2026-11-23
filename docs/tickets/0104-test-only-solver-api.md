# T-0104: A public, test-only solver API runs alongside the production paths with different semantics

Status: open

Severity: medium-high. Standards: proportionality (speculative code); testing (contract tests
exercise the contract production uses); layers and contracts (small public surface).

`TypeResolver`'s `Default`, `new`, `for_function`, `check_return`, `if_expression`, `declare`,
`reference`, and `instantiate` (`compose-types/src/solver.rs:446-448, 457-461, 502-535, 565-634,
636-694`) and `Signature` and `SignatureValidity` (`model.rs:335-362`) serve only
`tests/inference.rs` (852 lines, 30 calls). Production uses `InstantiateDeclaration`
(`declared.rs:311-361`) and its own conditional join (`body/flow.rs:314-386`), with different
semantics: `TypeResolver::instantiate` does not substitute inside projections while
`LowerDeclared` does, and `if_expression` ignores the expected type while `conditional_expected`
seeds the join with it. The tests of branch joining and generic instantiation therefore test code
production does not run, and `TypeResolver::new()` is what enabled T-0094.

Keeping `tests/inference.rs` as an integration test is also why `TypeResolver`, `Argument`,
`Branch`, `Outcome`, and `DiagnosticKind` are public.

Fix sketch: delete the test-only entry points; point `tests/inference.rs` at the operations
production uses (`equal`, `compatible`, `call`, `record_*`, `DeclaredSignature::instantiate`) or
move the cases to source-level tests; decide deliberately whether `TypeResolver` stays public.
