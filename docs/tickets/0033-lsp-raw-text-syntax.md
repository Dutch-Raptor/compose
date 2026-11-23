# T-0033: Language server recognizes syntax from raw text and masks a capture-cycle defect

Status: open

Severity: low. Standards: layers and contracts (levels of abstraction; the compiler owns language
syntax); misuse resistance (masking a defect).

- Completion finds its receiver with `prefix.rfind('.')` and an alphanumeric check
  (`compose-lsp/src/analysis.rs:210-220`).
- Hover detects literals with `text == "true" || text == "false" || text.parse::<i64>()`
  (`analysis.rs:1081-1083`), duplicating lexer knowledge; literal spellings that `i64::parse`
  rejects get no hover.
- `rename_identity` (`analysis.rs:513-522`) bounds a capture-chain walk by the symbol count and
  returns `None` on a cycle, presenting a defect as "not renameable".

Fix sketch: use syntax nodes and kinds for receiver and literal detection; make a capture cycle
`unreachable!` with a message that states the invariant.
