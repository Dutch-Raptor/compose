# T-0043: Coherence-unit ownership is a caller-supplied string, so the orphan rule can be bypassed

Status: open

Severity: high. Standards: misuse resistance (enforcement ladder: rung 6 without a reason where
rung 1 is practical); layers and contracts (typed identifiers).

CONTEXT.md defines the coherence unit as the ownership boundary for the orphan rule, but native
registration takes it as `owner: &str` (`register_from_cloned`, `compose-library/src/interfaces.rs:384`;
`register_native_implementation`, `interfaces.rs:467-473`) and compares strings
(`interfaces.rs:163-174`). Owners are derived two different ways: from `module_path!`
(`interfaces.rs:36-38, 457`; `compose-macros/src/interface.rs:106`) and from
`std::any::type_name::<T>().split("::").next().unwrap_or("native")` (`compose-library/src/lib.rs:119-126`),
whose output the standard library documents as unstable. `"compose_core"` and `"compose_library"`
appear as magic strings (`lib.rs:90, 98-101, 178-181`; `interfaces.rs:165, 631, 642, 690, 718`).

A host passing `"compose_core"` gains ownership of `Int`, `Bool`, `String`, and `Unit`; passing
another crate's name lets it implement foreign interfaces for foreign types. Both compile and
validate.

Fix sketch: a `CoherenceUnit` newtype whose values the `Library` mints (core, standard library,
one per registering host or extension); derive native owners in one place; compare identities.
