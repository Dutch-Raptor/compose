# Tickets

Tickets record known work that a change deliberately leaves for later: a deferred design fix, a
pre-existing standards violation, or a follow-up too large for the change that found it.

## Format

Each ticket is one file, `NNNN-short-slug.md`, numbered one past the highest existing ticket.
Its identifier is `T-NNNN`.

```markdown
# T-0001: <title>

Status: open

<The problem, with enough context to act on it without the change that found it.
A sketch of the fix, when known.>
```

## Lifecycle

When the work is done, set `Status: done` and keep the file, so identifiers are never reused
and references stay valid. Remove every `TODO` naming the ticket in the same change.

## TODOs

A `TODO` in source names an open ticket: `TODO(T-0001): <what is left here>`. Each ticket may be
named by several TODOs; each TODO names exactly one ticket. `scripts/check.ps1` rejects tracked
Rust TODOs outside vendored crates that name no ticket, a missing ticket, or a done ticket.
