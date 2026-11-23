# T-0063: Parser and formatter pass positional boolean flags, in differing orders

Status: open

Severity: medium. Standards: misuse resistance (enforcement ladder, rung 1: exhaustive enums in
place of flags).

- `pattern(p, reassignment, in_typed_pattern, seen)` (`compose-syntax/src/parser/pattern.rs:124-129`)
  and `pattern_leaf(p, seen, reassignment, in_typed_pattern)` (`pattern.rs:237-242`) take the same
  flags in different positions, and 13 call sites pass bare `true`/`false` (for example
  `pattern.rs:49, 52, 222, 225, 287`; `expressions.rs:93`; `funcs.rs:249`; `control_flow.rs:77`;
  `statements.rs:129`). The same parser already uses enums elsewhere (`funcs.rs:14-56`).
- `braces(children, list, forced, padded)` (`compose-format/src/layout.rs:133`) forwards to
  `delimited(nodes, open, forced, list, padded)` (`layout.rs:142-149`) with `list` and `forced`
  swapped relative to its own order; call sites pass bare booleans (`layout.rs:68, 76-83, 97, 109,
  300, 422`).

Swapping two flags compiles and silently changes behavior.

Fix sketch: small enums or a named options struct (`PatternContext`, a brace-style option).
