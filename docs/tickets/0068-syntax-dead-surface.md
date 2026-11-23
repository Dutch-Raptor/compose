# T-0068: compose-syntax carries speculative parameters, a phantom token kind, and forged test identities

Status: open

Severity: low. Standards: layers and contracts (depth and generality); misuse resistance (an
opt-out not named for what it skips).

- `parse_with_offset` (`compose-syntax/src/parser/mod.rs:107-114`) is not exported and only called
  with `0`; the `offset` parameter of `Parser::new` (`mod.rs:553-555`) exists only for it.
  `line_starts(source, offset)` (`compose-syntax/src/source.rs:112`) is only called with `0`, and
  `Lexer::column` (`compose-syntax/src/lexer.rs:47-56`) has no caller.
- `SyntaxKind::LineBreak` (`compose-syntax/src/kind.rs:78`) is never produced by the lexer; it acts
  as a "newline" pseudo-member of recovery sets (`parser/mod.rs:483-486`), yet `compose-format`
  still filters it (`compose-format/src/layout.rs:27`, `compose-format/src/lib.rs:112, 198`).
- `test_file_id()` (`compose-syntax/src/test_utils.rs:14-17`) returns a raw `FileId(1)` without the
  interner, so it names whatever path holds slot 1. `FileId::new` and `FileId::fake`
  (`compose-syntax/src/file.rs:317-338`) leak their lease for the life of the process, and
  `FileId::new` reads as the ordinary constructor.

Fix sketch: remove the unused parameters and `column`; replace `LineBreak` in recovery sets with
an explicit "at line start" flag; use `FileId::fake` in tests and rename the leaking constructors
(for example `FileId::leaked_for_tests`).
