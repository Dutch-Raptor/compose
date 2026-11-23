# T-0058: Operator accessors substitute a default operator for an impossible state

Status: open

Severity: high. Standards: misuse resistance (masking a defect).

`Binary::op` (`compose-syntax/src/ast/binary.rs:114-119`) falls back to `BinOp::Add`, `Unary::op`
(`compose-syntax/src/ast/unary.rs:14-19`) to `UnOp::Plus`, and `Assignment::op`
(`compose-syntax/src/ast/assignment.rs:20-25`) to `AssignOp::Assign`. The parser builds these
nodes only after eating an operator (`compose-syntax/src/parser/expressions.rs:30-34, 131-141`), so
a missing operator is a parser defect; if one ever occurs, checking and IR silently treat the
expression as `+`, unary `+`, or `=`.

Fix sketch: `.expect("a Binary node always contains its operator token")` and equivalents, or
make the operator a first-class child of the node.
