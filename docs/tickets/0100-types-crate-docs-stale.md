# T-0100: compose-types crate documentation is stale and presents the test-only solver API as the entry point

Status: open

Severity: medium. Standards: comments and documentation (crate documentation carries orientation;
no roadmap or history; describe the contract the code enforces).

`compose-types/README.md`, included as the crate documentation (`src/lib.rs:1`):

- teaches `for_function`, `declare`, `reference`, `check_return`, and `if_expression` as the
  "Producer contract", none of which production uses (see T-0104);
- says `_` "is reserved for future local type-inference syntax", although inference placeholders
  exist (`check.rs:1079`, `body/annotations.rs:79`);
- says only `Vec` iteration is checked and public iterator APIs "remain outside", contradicting
  ADRs 0031 and 0032;
- carries roadmap and history ("can later be replaced by an undo log", "future work", "initial
  static subset");
- does not orient readers to `check_program`, `check_checked_program`, `CheckedProgram`, or
  `FileCheckResult`.

Fix sketch: rewrite around `check_checked_program` → `CheckedProgram` / `InvalidProgram` →
`FileCheckResult`; move any remaining solver tutorial to the solver module; drop roadmap statements
or turn them into ticketed TODOs.
