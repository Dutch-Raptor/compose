# T-0101: Parameter lowering is duplicated five times with divergent recovery

Status: open

Severity: low-medium. Standards: proportionality; misuse resistance (duplicate diagnostic
cascades; assertion messages name invariants).

Function and method parameters (`compose-types/src/check.rs:1347-1381` `collect`,
`check.rs:2179-2223` `collect_method_parameters`), lambda parameters
(`body/callables.rs:84-110`), and function-type annotation parameters (`check.rs:1084-1112`,
`body/annotations.rs:83-107`) are lowered separately:

- the same condition gets different messages ("only simple value parameters", "only positional
  value parameters", "only simple lambda parameters");
- only `collect` reuses the parser's error through `syntax_cause`, so a method or lambda parameter
  with a parse error plausibly gets a second, cascaded diagnostic;
- `name.expect("named")` (`check.rs:1370, 2211`; `callables.rs:100`) and
  `expect("named parameter")` (`check.rs:1092`; `annotations.rs:91`) state an operation, while the
  invariant is that `ParamKind::Defaulted` always has a name, which the AST could return without an
  `Option`.

Fix sketch: one parameter-lowering helper parameterized by receiver handling and the type-lowering
callback; match on `ParamKind::Defaulted(named)` and use `named.name()` directly.
