# Type inference examples

These examples exercise the initial **static checker**. Run commands from the
repository root:

```sh
cargo run -p compose-cli -- check examples/type_inference/valid/02_push_constraints.cmps
cargo run -p compose-cli -- infer examples/type_inference/valid/02_push_constraints.cmps
cargo run -p compose-cli -- check examples/type_inference/errors/01_conflicting_push.cmps
```

`check` prints diagnostics and exits unsuccessfully when there are errors. A clean
file produces no checker output. `infer` runs the same checks and also displays
partial expression types, including useful known structure around `Unknown`.
The `file` command executes the separate runtime, whose feature set currently
differs from this static subset (these `Vec` builtins are currently available only to the checker).

## Valid programs

| Example | What to look for |
| --- | --- |
| [Return context](valid/01_return_context.cmps) | A return or local annotation supplies an empty vector's element type. |
| [Push constraints](valid/02_push_constraints.cmps) | Later uses constrain earlier constructors, including through aliases. |
| [Generic functions](valid/03_generic_functions.cmps) | Independent instantiation at each reference; rigid parameters in the definition. |
| [Function values](valid/04_function_values.cmps) | Function annotations, higher-order calls, and `Vec::new` versus `Vec::new()`. |
| [Branches and Unit](valid/05_branches_and_unit.cmps) | Joined values, returning arms, implicit Unit alternatives, and explicit discard. |
| [Nested functions](valid/06_nested_functions.cmps) | Forward references and independent nested items with explicit inputs. |

## Intentional errors

Each file should produce exactly **one** originating diagnostic. Comments explain
the expected location; the files deliberately remain invalid.

| Example | Expected diagnostic |
| --- | --- |
| [Conflicting push](errors/01_conflicting_push.cmps) | `true` conflicts with the earlier `Int` element requirement. |
| [Implicit return](errors/02_return_precedence.cmps) | The final `values` conflicts with the declared `Vec<Bool>` result. |
| [Branch conflict](errors/03_branch_conflict.cmps) | `false` conflicts with the earlier `Int` branch result. |
| [Missing inference information](errors/04_annotation_needed.cmps) | Add an annotation at the constructor because no element type is established. |
| [Partial signature](errors/05_partial_signature.cmps) | `Missing` is unresolved; both calls still return `Vec<Int>`. |
| [Explicit return first](errors/06_early_return.cmps) | `4` conflicts with `Vec<Bool>` established by the earlier return. |

See the [integration specification](../../docs/ast-typing-integration-spec.md)
for the milestone's supported and deferred features.
