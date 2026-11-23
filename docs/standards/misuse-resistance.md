# Misuse resistance

Incorrect use of an abstraction fails as early and as loudly as possible. The earliest failure
is a compile error; the latest acceptable one is a visible runtime failure at the point of
misuse.

## The enforcement ladder

For every way an abstraction can be misused, choose the highest practical rung. Whenever a
misuse is stopped lower, state why no higher rung is practical, in the code or the PR
description.

1. **Unrepresentable.** The type system rules the misuse out: role-specific newtypes, private
   fields behind validating constructors, typestate, exhaustive enums in place of flags or
   sentinel values, sealed traits, `#[must_use]`.
2. **Compile-fail evidence.** A `compile_fail` doctest proves the misuse does not compile,
   paired with a compiling example of the correct use.
3. **Explicit opt-out.** The checked path is the default. The path that skips a check is a
   separately named entry point or type (`*_unchecked`, `*_unverified`) whose documentation
   comment states what the caller now owes. Its name tells every reader that the abstraction
   has stopped doing the work.
4. **Caught by tests.** A contract test fails when the abstraction is misused.
5. **Loud at runtime.** A verifier or assertion that names the invariant fails at the point
   of misuse.
6. **Documentation only.** The contract states the obligation and nothing checks it. This rung
   always carries a stated reason.

## Defects and diagnostics

Every failure path is either a diagnostic or a defect.

- A **diagnostic** reports a mistake in the user's Compose source. That source is untrusted
  input: the compiler reports the diagnostic, recovers, and continues, as
  [ADR 0002](../adr/0002-preserve-partial-types-for-error-recovery.md) describes. Code
  reachable from user input returns diagnostics for every mistake that input can contain.
  Recovery values such as partial types belong only to paths that have reported, or will
  report, the diagnostic that justifies them.
- A **defect** is a bug in Compose itself. It fails loudly where it is detected, with a message
  that names the broken invariant.

Masking a defect is always a finding: substituting a default (`unwrap_or_default`, a fallback
type, an empty result) or a catch-all match arm for a state the code treats as impossible. A
fallback is legitimate only when it is the correct behavior for that input, which makes the
case ordinary control flow rather than a defect.

## Assertions

- **Cheap checks** stay on in every build: a lookup that must succeed, a variant that cannot
  occur. Use `expect`, `assert!`, or `unreachable!` with a message that states the invariant,
  not the operation.
- **Expensive consistency checks** run in tests and development builds: re-verifying IR,
  cross-checking correlated indexes, re-establishing a solver invariant. Use `debug_assert!` or
  `#[cfg(debug_assertions)]`.

A release build may skip an expensive check and continue. It never continues past a failed
cheap check.

## Host request boundaries

Long-lived hosts (the language server, the WebAssembly playground, the site server) catch panics
only at a documented request boundary. There the host reports the defect visibly, through an
editor notification or error response plus a logged backtrace, and discards any state the
failed request may have corrupted. The compiler pipeline itself lets panics propagate. The CLI
and tests let panics end the process.

## Review checks

For every abstraction a change adds or alters:

1. List the ways a caller could misuse it and the rung that stops each. Report each misuse
   stopped below the highest practical rung without a stated reason.
2. Check that each explicit opt-out is named for what it skips and documents what the caller
   owes.
3. Classify each new failure path as a defect or a diagnostic. Report panics on user input,
   and defects that are defaulted, swallowed, or reported as diagnostics.
4. Check that assertion messages state the invariant, that cheap checks stay on in release
   builds, and that only expensive checks are debug-only.
5. Report panic catching outside a documented host request boundary.

Review is complete when every misuse path of each changed abstraction is stopped at an
identified rung, with a stated reason for each rung below the highest practical one, and every
new failure path is handled as the defect or diagnostic it is.
