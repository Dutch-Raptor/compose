# T-0066: Token facts live in parallel hand-maintained tables

Status: open

Severity: low-medium. Standards: proportionality (duplication); layers and contracts (depth).

- Keywords are listed four times: `keyword` (`compose-syntax/src/lexer.rs:304-342`), `fixed_text`
  (`compose-syntax/src/kind.rs:183-265`), `descriptive_name` (`kind.rs:273-436`), and `is_keyword`
  (`kind.rs:478-510`). A keyword missing from `is_keyword` silently changes `expect(Ident)`
  recovery (`compose-syntax/src/parser/mod.rs:472`).
- `scanner::Delimiter` (`compose-syntax/src/scanner.rs:9-65`) duplicates
  `SyntaxKind::matching_delimiter` and `is_grouping` (`kind.rs:439-476`).
- `compose-format` defines its own `trivia` (`compose-format/src/layout.rs:26-28`: whitespace and
  line breaks), which differs from `SyntaxKind::is_trivia` (`kind.rs:173-175`: whitespace and
  comments).

Fix sketch: generate the keyword lists from one table (for example `fixed_text` plus a keyword
flag); derive `Delimiter` from `SyntaxKind` or drop it; name the formatter's notion distinctly or
reuse `is_trivia`.
