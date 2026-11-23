# T-0057: AST recovery mixes three mechanisms; default placeholders leak downstream and can panic

Status: open

Severity: high. Standards: layers and contracts (consumers depend on unstated internals); misuse
resistance (panics on user input); comments and documentation (documentation states contracts).

The AST reports a missing child three ways: an `Expr::Error`/`Pattern::Error` slot
(`compose-syntax/src/ast/error.rs`), `Option` from `try_*` accessors, and `Default` placeholder
nodes (`compose-syntax/src/ast/macros.rs:138-145`) returned through `SyntaxNode::cast_first` and
`cast_last` (`compose-syntax/src/node.rs:76-82`, `unwrap_or_default()`) by about 53 accessors. A
placeholder has empty text and a detached span, and accessors do not say they return one:
`ast/control_flow.rs:14-21, 39-45, 53-55, 84-90, 98-100`; `ast/func.rs:20-22, 103-109`;
`ast/path_access.rs:10, 31`; `ast/call.rs:18`; `ast/implementation.rs:18, 46, 55, 81, 104`;
`ast/ty.rs:106, 116, 127, 137, 168`; `ast/extension.rs:19, 32`. Shapes are inconsistent:
`FnItem::type_params()` returns a placeholder while `ClassDecl::type_params()` and
`InterfaceDecl::type_params()` return `Option`.

`compose-types/src/check.rs:962-963` relies on the internal convention that "a name the parser
could not find has a placeholder outside the tree". `ModuleImport::source()`
(`ast/module.rs:221-223`) calls `cast_first::<Str>().get()`; the parser accepts `import foo` with
a diagnostic (`parser/expressions.rs:349-352`), so `Str::get` (`ast/atomics.rs:99`) slices an
empty placeholder and panics (no caller today). `Int::get` (`ast/atomics.rs:51`,
`parse().unwrap()`) panics the same way. `ErrorNode::standing_for` (`ast/error.rs:46-48`) falls
back to the owner node for a case "the corpus harness has not found".

Fix sketch: settle one documented recovery model per accessor kind (slots for required
expressions and patterns, `Option` elsewhere); remove the `Default` placeholders or keep them only
behind a separately named opt-out; make `Str::get` and `Int::get` total; state each accessor's
absent-child behavior in its documentation comment.
