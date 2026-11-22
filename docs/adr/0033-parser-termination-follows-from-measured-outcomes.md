# Parser termination follows from measured outcomes

The parser must return on every input, because the editor parses whatever the user
has typed. Recovery inserts errors without consuming tokens, so a repeating rule
whose element neither consumes nor fails can run forever, adding one error node per
iteration until memory is exhausted. Compose guarantees termination structurally:
every repeating rule goes through one loop primitive, which measures each
element's progress itself and either continues after progress, stops at its stop
set, or reports one error and consumes the current token. Rules describe what they
did through a `Parsed` outcome derived by the parser from position and error
sequence, never chosen by the rule, so a rule cannot claim progress it did not make.

## Considered options

- A global step counter, as rust-analyzer uses, turns a stall into a panic but does
  not prevent it, and fires on correct code that looks ahead a long way. It remains
  an option for speculative parsing, where revisiting a position is legitimate.
- A no-progress guard written into each loop, as the parser used before this
  decision, depends on every future loop remembering it; several did not.
- A debug-only trap on a stalled iteration, as swift-syntax uses, would also fire on
  deliberate recovery that tests want to observe. Recovery from a stall is ordinary
  list recovery here and is tested like any other error.

## Consequences

A hand-written token loop in a grammar rule is a defect, even when it happens to
make progress. One error per position bounds memory as a consequence, and a
debug-build node budget proportional to the input checks that bound. How a rule
decides that a token belongs to an enclosing rule is a separate decision; the
primitive's explicit stop set is the first answer.
