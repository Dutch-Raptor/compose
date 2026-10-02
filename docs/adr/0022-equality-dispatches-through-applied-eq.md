# Equality dispatches through applied PartialEq

Status: accepted.

Compose equality selects the left operand's `PartialEq<RightType>` implementation and
calls its Bool-returning `eq` method. `!=` negates the same operation rather than
providing an independently overridable inequality implementation. Cross-type
implementations are directional: `A: PartialEq<B>` does not generate
`B: PartialEq<A>`. Operators
insert no `From`/`Into` conversions. Identity remains a separate `is` operation.

Include `PartialEq<T>`, `==`, and `!=` in the general interface milestone alongside
conversions, replacing the evaluator's independent built-in equality path with
checked witness dispatch. Other operator families are deferred because their
result types and contracts need a separate design.

Use a documented partial-equality contract: symmetry and transitivity wherever
the corresponding implementations exist, without universal reflexivity. Defer a
stronger same-type `Eq` contract until superinterfaces are designed, rather than
silently exempting floating-point values from a promised equivalence relation.

`PartialEq` remains a language-core contract: operators reference its canonical
identity independently of imports and shadowing. A replaceable standard library
supplies implementations and its own prelude; configurable language-role binding
is deferred until a concrete use case appears.
