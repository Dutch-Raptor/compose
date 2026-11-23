# T-0049: The retired syntax evaluator's runtime still makes up about half of compose-library

Status: open

Severity: high. Standards: layers and contracts (depth and generality: no surface without
expected use); misuse resistance (defects reported as diagnostics). ADR 0028 removed the
syntax-tree evaluator, and `docs/typed-ir-plan.md` milestone 4 places the new interpreter in a
separate crate that exposes neither heap objects nor frames.

No type in the workspace implements `Vm` (`compose-library/src/vm.rs:15`), and `compose-ir` does
not depend on `compose-library`. Outside the crate, consumers use only `World`, `diag`,
`Library`/`type_info`, `resolution_environment`, `Sink`, and `NativeType`. Code with no live
executor includes all of `gc/` (about 440 lines), `foundations/iterator/` (about 1,040) and
`foundations/ops/` (about 220), `engine.rs`, `repr.rs`, `support.rs`, `SyntaxContext`
(`world.rs:91-93`), the `Scopes` stack and binding state in `scope.rs`, most of `args.rs`, value
navigation and four parallel renderers in `value.rs`, `Closure` (holds a `SyntaxNode`, never
constructed) and `FuncKind::Forwarding` in `types/func.rs`, runtime methods in
`types/{vector,map,range,boxed,class}.rs`, `int.rs:12-34`, diagnostic tracing types, and the
global function bodies. `#[func]` still generates runtime closures for every native function.
Error codes E0012 and W0001 are produced only here (`support.rs:48`, `scope.rs:707`), so
`compose explain` documents diagnostics that cannot occur.

Latent defects inside it: user-value overflow and modulo by zero panic (`ops/mod.rs:23, 31`);
`Option<T>` is conflated with Unit (`cast/mod.rs:40-47`, `into_value.rs:23`); `IterValue::eq`
always returns false (`iterator/mod.rs:48-53`); `vec_iter.rs:1, 11` documents a "snapshot
iterator", a CONTEXT.md _Avoid_ term that contradicts ADR 0030; and impossible states are
reported as user diagnostics (`interfaces.rs:602-606, 666-669`; heap use-after-free as a
`StrResult` in `gc/mod.rs:143-157` and `types/vector.rs:118-187`; a mistyped `HeapRef` built
through the public `From<UntypedRef>` at `gc/mod.rs:117-127` panics claiming use-after-free;
`foundations/scope.rs:353-361` fabricates an `Unbound` error after `debug_assert!(false, ..)`).
Every `World` implementor stubs `now`, `write`, and `read` (`world.rs:48, 54-63`), whose only
callers are the dead `print`/`println`.

Fix sketch: delete the runtime in preparatory commits and keep the declaration side (native type
definitions, checked signatures, `type_info`, interface registration validation, `World`,
`diag`); split `#[func]` so it emits signatures only; retire or re-home E0012 and W0001; revisit
the `World` I/O methods once execution returns.
