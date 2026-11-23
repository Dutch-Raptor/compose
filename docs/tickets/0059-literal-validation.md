# T-0059: String escapes are never validated, and out-of-range integers lex as floats

Status: open

Severity: medium. Standards: misuse resistance (code reachable from user input returns
diagnostics for every mistake it can contain).

- `Str::get` (`compose-syntax/src/ast/atomics.rs:113-133`) keeps an unknown escape or an invalid
  `\u{..}` verbatim, the lexer accepts any escape (`compose-syntax/src/lexer.rs:251-264`), and no
  later phase checks escapes. `"bad \q \u{110000}"` type-checks as a `String` with no diagnostic
  (reproduced).
- A digit run that fails `parse::<i64>()` but passes `parse::<f64>()` is lexed as `Float`
  (`lexer.rs:217-225`), so `let n = 99999999999999999999;` reports only "expected an expression"
  for the whole statement (reproduced).

Fix sketch: validate escapes in the lexer, producing an error node or diagnostic, and let
`Str::get` assume validated input; lex all-digit text as `Int` and report "integer literal out of
range".
