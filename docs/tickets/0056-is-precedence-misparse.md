# T-0056: `is` is consumed before its precedence check, so `a + b is T` misparses

Status: open

Severity: high. Standards: misuse resistance (wrong diagnostic for valid input); testing (no
contract test for `is` precedence).

`compose-syntax/src/parser/expressions.rs:89-95` eats the `is` token and only then checks
`Precedence::Is < min_prec`. `Is` ranks below sums, products, and comparisons
(`compose-syntax/src/precedence.rs:9`), so while parsing the right operand of a tighter operator
the `is` lands inside the `Binary` node and the pattern is orphaned.
`fn main() { let a = 1; let b = 2; let c = a + b is Int; }` reports
`error[E0006]: expected a semicolon after a statement` at `Int` (reproduced with `compose infer`).
Every `x <op> y is P` with `<op>` among `+ - * / == < & | ^` is affected. The `::`, `.`, and `[`
arms (`expressions.rs:98-128`) use the same eat-then-check order, harmless only because their
precedences are never below `min_prec` today.

Fix sketch: check precedence before consuming (`if p.at(IsKW) { if Precedence::Is < min_prec { break; } p.eat(); .. }`)
and apply the same order to the other postfix arms; add parse-tree tests for `a + b is T` and
`a == b is T`.
