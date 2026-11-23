# Testing

Compose uses two kinds of tests. Both are welcome; they differ in what they establish and in
when they may change.

## Contract tests

A contract test exercises an abstraction from outside, through the same contract its consumers
use. Every abstraction with a contract has contract tests covering its documented behavior,
including rejected inputs and the earlier state that rejection preserves.

A contract test changes only when the contract changes. Changing or deleting one is a breaking
change: review the affected callers and documentation in the same change.

A deep internal mechanism, such as unification inside the solver, has a contract of its own one
level down. Tests through that inner contract are contract tests at that level.

## Implementation tests

An implementation test is an in-module white-box test of how code does its job: a tricky loop,
an internal data structure, an intermediate state. It may reach into private state. It belongs
to the implementation, so rewrite or delete it freely when the implementation is refactored.

An implementation test supplements contract tests. Documented behavior always has contract-test
evidence of its own.

## Misuse tests

Tests carry rungs 2 and 4 of the [enforcement ladder](misuse-resistance.md#the-enforcement-ladder).
Pair each `compile_fail` example with a compiling example of the same accessors, so a misspelled
or missing item cannot pass as protection.

## Review checks

1. For each changed contract, identify the contract tests that cover it. Report documented
   behavior covered only by implementation tests.
2. Check that each changed or deleted contract test corresponds to an intended contract change
   with its callers reviewed.
3. Check that each `compile_fail` example has a compiling counterpart.

Review is complete when every changed contract has contract-test evidence.
