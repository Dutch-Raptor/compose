# T-0074: Interface bounds are positional `(T, T, EvidenceMode)` tuples that invite swapped slots

Status: open

Severity: medium. Standards: misuse resistance (rung 1: unrepresentable).

`FunctionSignature::bounds` and `InterfaceImplementation::bounds`
(`compose-typeinfo/src/semantic.rs:680, 896`) are tuples whose documentation does not say which slot
is the target. More than a dozen consumers rename the slots ad hoc as `(ty, interface)`,
`(target, interface)`, or `(subject, interface)`: `compose-typeinfo/src/registry.rs:376, 784, 941`;
`compose-ir/src/emit.rs:66, 82`; `compose-types/src/body/callables.rs:220`,
`check/declarations.rs:144`, `check/library.rs:71`, `check/report.rs:309`, `check.rs:332, 2626`,
`declared.rs:97`, `solver/interfaces.rs:115, 253`. Meanwhile `compose-typeinfo/src/coherence.rs:13-18`
defines a private `ProofGoal { target, interface, mode }` for the same concept. Swapping target and
interface compiles and silently inverts evidence obligations.

Fix sketch: a public `InterfaceBound<T> { target, interface, mode }` in `semantic.rs`, reused by
`coherence`.
