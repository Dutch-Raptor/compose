# T-0095: Two implementation-template matchers disagree about `!`

Status: open

Severity: medium. Standards: layers and contracts (one decision, one owner); proportionality.

`matches_template` on `DeclaredType` (`compose-types/src/check/associated.rs:198-234`) includes
`(Never, Never)`, while `TypeResolver::matches_template` (`compose-types/src/solver/interfaces.rs:165-204`)
has no `Never` arm, so `!` falls to `_ => false`. Declared projection normalization uses the first
and body evidence search the second. Given `interface I { type Item; } impl I for ! { type Item = Int; }`,
`<! as I>::Item` normalizes at declaration time, but a body requirement `!: I` finds no evidence.

Fix sketch: one matcher, generic over the leaf type, in `compose_typeinfo::coherence` (which already
owns `unify`, `substitute`, and `parameters`), with a contract test covering `!`.
