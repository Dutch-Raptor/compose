# T-0113: The same identifier names different types across adjacent layers

Status: open

Severity: low. Standards: layers and contracts (domain vocabulary and seam terminology).

- `DeclaredType` is `TypeExpr<Infallible, Infallible>` in `compose-typeinfo/src/semantic.rs:659`
  but `TypeExpr<Infallible, DiagnosticId>` in `compose-types/src/declared.rs:9`; both are public,
  and `compose-types/src/check/library.rs:9-14` converts one into the other.
- `FunctionParameter` and `ParameterMode` exist in both `compose-typeinfo/src/semantic.rs:123-142`
  and `compose-ir/src/types.rs:9-27`.

Readers and imports confuse them (see `compose-types/tests/ast.rs:1719`).

Fix sketch: rename one side by role, for example `PortableType` versus `CheckedDeclaredType`, and
`IrParameter`.
