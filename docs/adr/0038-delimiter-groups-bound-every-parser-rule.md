# Delimiter groups bound every parser rule

The editor parses code as it is typed, and a missing or mistyped closer is among the
most common errors in it. A recursive-descent parser over a flat token stream ends a
group wherever the rules inside it happen to stop. A missing `}` therefore lets one
function take in the next, and a skip that looks for `{` can leave its own block.
Recovery sets help only at the rules that check them.

Compose matches delimiters before parsing. A delimiter table records where every
`(`, `[`, and `{` group ends: at its closer, at a mistyped closer, or where a missing
closer belongs. Inside a group the parser reads the token at that point as the end of
input, so no rule can consume past it, and only the rule that opened the group closes
it. Balanced delimiters are matched by structure alone. Indentation is consulted only
for a group that structure leaves unclosed, to decide where its missing closer
belongs and which misplaced closer was meant for it, and only when the group's
contents are indented. An unclosed `(` or `[` also ends at a `;` at its level,
since no statement ends inside one.

## Considered options

- Recovery sets alone, as rust-analyzer uses and Compose used before this decision.
  Every rule that can stop and every skip needs the right set, and several skips
  did not have one. A missing closer still ends up wherever a rule stops.
- Token trees with indentation used only in diagnostics, as rustc does: its lexer
  matches delimiters, and `same_indentation_level` only chooses which opener an
  error names. Structure is safe, but a group missing its closer still extends to
  the next matching closer or the end of the file, so the tree the editor works with
  keeps the wrong shape.
- Indentation as structure everywhere, an offside rule. Compose's grammar is not
  layout-sensitive, and correct code that is oddly indented would change meaning.

## Consequences

Correct code parses the same whatever its indentation. The end of an unbalanced
group depends on the lines after it up to the next dedent, so an incremental reparse
of such a group must include them. Inside a group, `End` means the end of that
group; a rule never sees the closer of its own group, and lookahead stops there too.
Consuming an opener without entering its group is a defect, and a skip consumes a
group it meets whole. The closers no longer need to be in recovery sets, which keep
only the statement anchors. Parsing lexes the input once more to build the table.
