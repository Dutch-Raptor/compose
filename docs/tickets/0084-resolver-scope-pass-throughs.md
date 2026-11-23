# T-0084: Resolver scope state is three layers of pass-throughs, two of them named `Scopes`

Status: open

Severity: medium. Standards: layers and contracts (pass-throughs that hide nothing); proportionality.

`state::Scopes` (`compose-resolve/src/resolver/state.rs:117-224`) forwards to `Frames`
(`compose-resolve/src/scope.rs:206-351`), which forwards to `scope::Scopes` (`scope.rs:131-203`).
Pure forwards: `state.rs:152-154, 162-191, 204-206, 216-218`; `scope.rs:196-202, 320-334`.
`Symbols::insert`, `get`, `get_mut`, and `canonical` (`state.rs:63-80`) forward to `SymbolTable`.
The real logic (ID allocation, the global scope, frame stacks) fits in one type that owns the scope
invariants.

Fix sketch: collapse into one scope-stack owner and remove the forwarding wrappers; do it together
with T-0069 and T-0081.
