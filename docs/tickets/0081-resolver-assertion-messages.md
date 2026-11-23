# T-0081: Resolver assertion messages state operations, not invariants, and a defect has a public error type

Status: open

Severity: low. Standards: misuse resistance (assertions name the invariant; cheap checks stay on).

- `compose-resolve/src/scope.rs:176, 193, 242, 251, 257, 280, 305` say "No scopes to exit, this is
  a compiler bug." rather than the invariant (frame enter and exit calls are balanced).
- `scope.rs:348` uses `debug_assert_eq!` for a cheap kind check.
- `TopScopeNotFlowError` (`scope.rs:135-148`, `resolver/state.rs:209-213`) is a public error type
  for a defect that is immediately `.expect`ed.
- `compose-resolve/src/resolver.rs:207, 280, 323, 405` word one invariant four ways, although
  `resolver.rs:204` already has an `expr_id` helper.

Fix sketch: reword as invariants; `assert!` for the kind check; replace the error type with an
assertion; route all lookups through the `expr_id` helper.
