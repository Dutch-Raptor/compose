# Design process

Strategic programming treats design as part of every change. Working code that leaves the design
worse is unfinished.

## Design before code

Write a design document, `docs/<topic>-design.md`, before implementing a change that:

- adds a crate or a public seam between crates,
- adds a semantic fact that one compiler phase produces and another consumes, or
- is hard to reverse.

The design document states the problem, the proposed contract, at least two genuinely different
alternatives with their trade-offs, and the choice with its reason. Design it twice: the second
design exposes the first one's assumptions.

Record the chosen decision as an ADR in `docs/adr/` when it is hard to reverse, surprising
without context, and the result of a real trade-off. Multi-commit work may add a plan,
`docs/<topic>-plan.md`, for sequencing.

A smaller change that still faced a real design choice records its alternatives in the PR
description.

## Fix flaws before building on them

When a change runs into a design flaw, such as a leaking abstraction, a missing operation, or the
wrong invariant owner, fix the design in a preparatory commit and make the behavioral change on
top of it.

When the fix is too large for the change at hand, work around the flaw visibly: open a
[ticket](../tickets/README.md) describing the flaw, mark the workaround with a `TODO(T-NNNN)`
naming it, and state in the PR description why the fix was deferred.

## Review checks

1. For each change that meets a design trigger, check that a design document with at least two
   alternatives exists.
2. Check that every design flaw the change ran into is fixed in a preparatory commit or worked
   around visibly with a ticket. Report silent workarounds.
3. Check that preparatory commits change no behavior and precede the behavioral change.

Review is complete when every design trigger has its document and every flaw the change met is
either fixed or ticketed.
