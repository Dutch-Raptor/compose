# T-0007: HIR emitter re-derives implementation routes the checker already decided

Status: open

Severity: medium-high. Standards: compiler phases (each fact has one producing phase).
`docs/typed-ir-plan.md` says lowering consumes complete implementation-witness plans and never
infers them again.

- Override-to-method binder substitutions are built by zipping two filtered parameter lists by
  position (`compose-ir/src/emit/hir/dispatch.rs:173-192`). A length mismatch truncates silently,
  and `substitutions[parameter]` (line 196) then panics without an invariant message.
- Each override bound's witness source is the first structurally equal bound found
  (`dispatch.rs:221-243`); the receiver witness position comes from pattern-matching bounds
  (`dispatch.rs:61-64`).
- An implementation counts as native when no `implementation_sources` entry exists
  (`dispatch.rs:104-108`).
- `default_body_bounds` (`dispatch.rs:259-281`) makes the self witness concrete in default
  bodies, a typing rule the checker already applies and that
  `compose-ir/src/verify/dispatch.rs:162` encodes a third time.
- Implementation binder order is recomputed by walking types
  (`compose-ir/src/emit/hir/evidence.rs:384-402`).

With two structurally equal bounds the emitter can pick a different one from the checker, and
each new language rule must change in up to three places.

Fix sketch: have `compose-types` export, per implementation, each method's route (override
function, type arguments, evidence sources, argument slots, or default or native), the binder
order, and default-body witness modes. The emitter then only translates identities.
