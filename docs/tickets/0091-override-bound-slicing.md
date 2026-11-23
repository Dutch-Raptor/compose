# T-0091: Override checking slices a method's bounds by a syntactic count, panicking on user input

Status: open

Severity: high. Standards: misuse resistance (panic on user input); invariant ownership (a
signature mixes own and inherited bounds).

`compose-types/src/check.rs:2025-2043` counts the `method.bounds()` requirements in the syntax and
then takes `&actual.bounds[..actual_requirement_count]`; `check.rs:2015-2034` does the same on the
contract side with `.take`. A lowered signature's `bounds` holds the method's own valid bounds
followed by the implementation header's (`check.rs:1906-1908`, `check/declarations.rs:283-294`),
while the syntactic count also includes requirements that failed to lower (`check.rs:600-641`
drops a requirement whose interface fails to lower).

- With no header bounds and one invalid requirement, for example
  `fn show<T>(self, x: T) -> Int where T: Int` inside `impl Show for A`, the slice is out of range
  and panics.
- With header bounds, the slice silently includes a header bound in place of the method's own, and
  the user gets a spurious "override must preserve its interface requirement scheme" error.

Confirmed by reading; not executed.

Fix sketch: store a declaration's own bounds separately from inherited ones (`own_bounds` and
`inherited_bounds`, or a recorded own-bound count in `DeclaredSignature`); compare own bounds
without consulting the syntax again; add a diagnostic test with an invalid bound in an override.
