# T-0031: Semantic-token and report encodings rely on hand-synchronized index tables

Status: open

Severity: low. Standards: misuse resistance (enforcement ladder: rung 6 without a reason where
rung 1 is practical).

- `compose-lsp/src/tokens.rs:46-64` (`token_type`) returns literal indices 0-14 that must match
  the order of `TYPES` (`tokens.rs:9-25`).
- `compose-lsp/src/report.rs:37-45` maps role names to the `ROLES` strings (`report.rs:15-32`) and
  falls back to `u8::MAX` when a name is misspelled, so that text silently loses its role.

Reordering `TYPES` or misspelling a role compiles and silently miscolors output.

Fix sketch: map `Tag` to `SemanticTokenType` and compute the index from the table; model report
roles as an enum used as `role as u8` with `ROLES[role]`.
