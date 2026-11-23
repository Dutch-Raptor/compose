# T-0096: Lambda captures are dropped silently when their facts are missing

Status: open

Severity: medium. Standards: misuse resistance (masking a defect).

`compose-types/src/body.rs:84-95` uses `filter_map` with `?` on `symbols().get`, on the
`SymbolOrigin::Capture` match, and on `binding_types().get(binding)`;
`body/callables.rs:40-57` uses `.unwrap_or_default()` on `lambda_captures().get(..)` and `continue`
on a missing symbol or non-capture origin. Name resolution names the captures, so a capture
without a symbol, capture origin, or binding type is an internal inconsistency; it is dropped from
`TypedCapture` with no signal, and lowering would build a closure environment missing a slot.
`with_body_facts` (`solver.rs:346-353`) checks only the captures that survived.

Fix sketch: `expect`s naming the invariant ("a resolved capture has a capture origin and a
finalized binding type"); keep `unwrap_or_default` only for a lambda with no captures.
