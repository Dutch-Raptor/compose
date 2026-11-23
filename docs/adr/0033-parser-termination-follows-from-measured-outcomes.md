# Parser termination follows from measured outcomes

The parser must return on every input, because the editor parses whatever the user
has typed. Recovery inserts errors without consuming tokens, so a repeating rule
whose element neither consumes nor fails can run forever, adding one error node per
iteration until memory is exhausted. Compose guarantees termination structurally:
every list loop goes through one loop primitive, which measures each element's
progress itself and either continues after progress, stops at its stop set or at a
token a rule around it can use, or consumes the current token, reporting it unless
an error is already reported there.
Rules describe what they did through a `Parsed` outcome derived by the parser from
its position and error count, never chosen by the rule, so a rule cannot claim
progress it did not make.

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

A list loop written by hand in a grammar rule is a defect, even when it happens to
make progress. Loops that consume a token as their first step, such as
`while p.eat_if(..)`, cannot stall and keep their form. An error that consumes
nothing merges into an earlier error at the same position, so errors are bounded by
the number of tokens, and a debug-build node budget proportional to the input
checks that bound; merges count against it, so a stall cannot grow a single error
either. How a rule
decides that a token belongs to an enclosing rule is a separate decision. The
primitive's stop set was the first answer; it now scopes a recovery set per element,
and delimited groups from a token-tree lexer may later replace both.
