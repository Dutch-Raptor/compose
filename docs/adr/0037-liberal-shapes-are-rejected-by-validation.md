# Liberal shapes are rejected by validation, not the parser

Some forms the language forbids still have one obvious reading, such as `pub let x = 1`
or `f(a = 1)` for `f(a: 1)`. A syntax error makes the piece it spoils unknown to
analysis, so rejecting such a form in the parser also discards the binding's type or
the call's checks around it. Compose therefore accepts a forbidden form in the grammar
when it passes three tests, and rejects it in a validation walk over the tree instead:
it has one obvious reading; widening the grammar to accept it changes the parse of no
input that parses today; and rejecting it in the parser costs something measurable,
such as cascading diagnostics or lost structure. Such a form is a liberal shape. Its
validation diagnostic is an error, so the program is still invalid, but it never
becomes the cause of an unknown, and analysis continues under the obvious reading.

Validation diagnostics are a typed enum in `compose-syntax`, separate from
`SyntaxError`, and `compose-library` renders them to `SourceDiagnostic`. The walk
decides which rule a shape breaks and records the spans involved; wording, labels, and
fixes live in the renderer, where they can grow without touching detection.

## Considered options

- Keeping these forms as syntax errors is the simplest grammar, but each one turns a
  readable binding or call into an unknown and suppresses the checks that depend on it.
- A syntax error whose repair is certain could be analysed as if repaired. That breaks
  the rule that a syntax error spoils its piece, so every consumer of the tree would
  have to tell repairable errors from the rest.
- Reusing `SyntaxError` for validation diagnostics would let them be found where the
  checker looks up causes, so a misplaced one would silently spoil analysis.
- Producing `SourceDiagnostic` directly is not possible from `compose-syntax`, which
  `compose-library` depends on, without first moving the shared diagnostic type down.

## Consequences

The grammar is wider than the language on purpose: a parser rule that accepts a
forbidden form is not a bug to tighten, but a liberal shape without a validation rule
is, because it is accepted silently. `pub` on a block-local item was such a case before
the walk existed. A form that fails the tests stays a syntax error even when its
intended meaning is guessable, as assignment in other expression positions and `self`
outside a method do. The formatter formats any tree without syntax errors and keeps
its tokens, so a new shape needs no change there; `tree-sitter-compose` is a tolerant
editor grammar that already accepted the first shapes.
