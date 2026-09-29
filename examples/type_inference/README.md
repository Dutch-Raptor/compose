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
differs from this static subset. Vec construction and the limited checked member
API now have runtime implementations; runtime type enforcement remains deferred.

## Valid programs

| Example | What to look for |
| --- | --- |
| [Return context](valid/01_return_context.cmps) | A return or local annotation supplies an empty vector's element type. |
| [Push constraints](valid/02_push_constraints.cmps) | Later uses constrain earlier constructors, including through aliases. |
| [Generic functions](valid/03_generic_functions.cmps) | Independent instantiation at each reference; rigid parameters in the definition. |
| [Function values](valid/04_function_values.cmps) | Function annotations, higher-order calls, and `Vec::new` versus `Vec::new()`. |
| [Branches and Unit](valid/05_branches_and_unit.cmps) | Joined values, returning arms, implicit Unit alternatives, and explicit discard. |
| [Nested functions](valid/06_nested_functions.cmps) | Forward references and independent nested items with explicit inputs. |
| [Strings, Vec, and loops](valid/07_strings_vectors_loops.cmps) | Registered members, homogeneous literals, and Unit-returning loops. This example also runs with `file`. |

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

## Combined diagnostic stress test

[Diagnostic stress test](stress/diagnostic_stress.cmps) combines errors in eleven
commented sections plus a generic Unit case in one parseable file. Run it from the repository root:

```sh
cargo run -p compose-cli -- check examples/type_inference/stress/diagnostic_stress.cmps
cargo run -p compose-cli -- infer examples/type_inference/stress/diagnostic_stress.cmps
```

Both commands intentionally exit unsuccessfully. The current baseline is **43
diagnostics** (excluding Rust build warnings), with no parser errors. This is an
exploratory stress fixture; the count can change as recovery improves.

| Sections | Diagnostic behavior to inspect |
| --- | --- |
| 1–3 | First-use evidence through aliases, repeated bad uses, annotation and assignment mismatches, early-return constraints, and implicit return conflicts. |
| 4 | Nested branch conflicts combined with invalid conditions, implicit `()` alternatives, and invalid operator operands. |
| 5 | Full enclosing types for nested vector and function mismatches. |
| 6 | Multiple bad arguments in one multiline call, too few/many arguments to functions and methods, non-callable values, and constructor/function confusion. |
| 7–8 | Infinite types, unconstrained constructors and generic calls, and annotation requests shared across aliases. |
| 9 | Rigid generic parameter conflicts in both a local annotation and a return. |
| 10 | Unresolved annotations and values alongside independent type errors; known signature structure survives recovery. |
| 11 | Immutable assignment and receiver errors alongside an ordinary assignment mismatch. |
| Generic Unit case | `map(identity, ())` establishes `()` before the conflicting `Int` local annotation. |

Useful baseline details when evaluating improvements:

- Section 6 emits both a shape mismatch and an inference request at the mistaken
  constructor; section 7 emits an inference request as well as the infinite-type error.
- Section 9 renders the rigid generic parameter by its source name, `T`.
- Section 10 reports `Missing` and `absent_value` once each. Both calls to
  `partial_signature` retain `Vec<Int>`, so their incorrect pushes are still diagnosed.
- `infer` reaches the valid `identity(increment(41))` expression and reports `Int`
  despite the earlier failures.
