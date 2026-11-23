# T-0009: HIR feature fixtures assert on printed text instead of semantics

Status: open

Severity: medium. Standards: compiler phases (feature-specific assertions); testing (contract
tests cover documented behavior). `compose-ir/tests/README.md` asks for assertions that
distinguish the correct result from a merely well-formed one.

- `compose-ir/tests/ir.rs:515-524` (generic direct call) only checks that `type_arguments` and
  `Initialize` appear in the printed text.
- `ir.rs:526-536` (variadic and default slots) checks that `Variadic`, `Default`, and `Yield`
  appear, not that `choose(1, 2, 3)` maps 1 to `first`, [2, 3] to `rest`, and the default to
  `fallback`.
- `ir.rs:539-544` and `599-607` are substring checks only; `ir.rs:691-715` (loops) checks only
  that some `Break` and `Continue` exist.
- `compose-ir/tests/contracts.rs:146-169` ("associated calls use the checked member selection")
  asserts that some `CallTarget::Function` exists in `main`, not that it targets `make`.
- `verify_hir(&program).unwrap()` is repeated after `support::program` has already verified:
  `ir.rs:518, 530, 550, 653, 694, 721`; `contracts.rs:120, 151`.

Swapping argument slots, binder order, or the call target would still pass, and the substring
checks tie the tests to `Debug` output (see T-0011).

Fix sketch: match on HIR structure (callee identity, the `CallArgument` sequence with node kinds,
`type_arguments` against the expected `TypeKind`) and remove the redundant verify calls.
