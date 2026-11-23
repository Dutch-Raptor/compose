# T-0064: Syntax and formatter documentation is false in places and missing for most AST accessors

Status: open

Severity: low-medium. Standards: comments and documentation (documentation states the contract the
code enforces; document by role).

False statements:

- `expr_with_braces` (`compose-syntax/src/parser/expressions.rs:309-321`) documents map-literal and
  destructuring-assignment disambiguation, but the code (`322-343`) returns only `Block` or
  `Lambda`.
- `compose-syntax/src/parser/funcs.rs:226-227`: the message says modifiers "go before the
  expression in named arguments" while the label says to move them right of the `=`; named
  arguments use `:` (`funcs.rs:220`).
- The `Parser` documentation (`compose-syntax/src/parser/mod.rs:124-151`) says it emits
  `InnerNode` entries on invalid input and restates field documentation in prose.

Missing contract documentation, including each accessor's absent-child behavior (see T-0057):
roughly 20 undocumented public items each in `ast/module.rs` and `ast/func.rs`, 19 in
`ast/implementation.rs`, 17 in `ast/ty.rs`, 14 in `parser/mod.rs`, 11 each in `ast/class.rs` and
`ast/atomics.rs`, and more elsewhere; all `Expr` variants (`ast/expr.rs:179-206`); `ImportPath`
fields (`ast/module.rs:48-52`); and `compose_format::Options` and `Error`
(`compose-format/src/lib.rs:10-11, 21-22`).

Fix sketch: correct the false statements now; document accessors after T-0057 settles the
recovery model.
