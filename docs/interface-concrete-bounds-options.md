# Concrete generic requirements: options and scenarios

Status: historical proposals, superseded by the accepted semantics and plan in
[interfaces-design.md](interfaces-design.md). In particular, concrete requires
type-directed selection and never accepts existential forwarding, even if the
interface has no concrete members. It is a per-bound qualifier, not a type-wide ban.

## Default capability

An opt-in design lets an ordinary interface bound supply its dynamic surface, while
an explicit concrete requirement supplies restricted members too. An opt-out design
gives ordinary bounds the full contract and requires syntax to admit forwarded
existential implementations. Inferring the requirement from a generic body is not
recommended: it would make externally visible constraints depend on implementation
details, contrary to independently checked, declared generic contracts.

Recommendation: opt in to concrete capabilities. General forwarding and formatting
functions then remain usable with both ordinary implementations and existential values.
Missing capabilities are diagnosed where a restricted member or restricted callee
requires them, with a suggested explicit bound.

## Scenarios

- Formatting: `describe<T>(x: T) where T: Named` only calls `name`. It should accept
  existential `Named` and ordinary implementing types without an extra annotation.
- Same-type comparison: calling `concrete fn same(self, other: Self)` requires full
  implementation evidence for the same `T`, not two forwarded witnesses that may
  hide different types. Its signature must declare the stronger requirement.
- Cross-type equality: `Eq<Rhs>` has `eq(self, other: Rhs) -> Bool`. It can forward a
  dynamic implementation for a fixed `Rhs` without requiring concrete capabilities
  from either the receiver type or `Rhs` merely because their values are arguments.
- Conversion: `convert<S, D>(x: S) -> D where S: Into<D>` uses a dispatchable receiver
  operation. `construct<S, D>(x: S) -> D where D: From<S>` uses a concrete associated
  operation and needs stronger evidence for that bound. The source should not become
  concrete merely because the destination constructor is concrete.
- Dynamic defaults: a generic formatter may call a dispatchable default which uses
  restricted members internally. That default has already been instantiated with
  the original implementation evidence; its internal calls do not add requirements
  to the formatter's public bounds.
- Forwarding wrappers: a generic wrapper around a concrete-requiring generic function
  must declare the same requirement. No type information is recovered by silently
  propagating inferred constraints beyond the body.
- Containers: making a nominal `Wrapper<Named>` eligible for a full interface
  implementation need not require its field type `Named` to be concrete. A wrapper's
  own implementation is distinct from forwarding an erased underlying witness.
- Identity conversions: the blanket `From<T> for T` is an actual full implementation
  even when `T` itself is an existential value type. A blanket ban on existential type
  arguments would exclude that otherwise implementable constructor.

## Requirement granularity

`where T: concrete` could classify the type argument itself and apply to all its
bounds. `where T: concrete Named` could instead require full implementation evidence
for one applied interface. These are distinct semantic choices, not merely spellings.
Both are illustrative candidate syntax.

A per-bound requirement can distinguish a dynamic forwarded `Named` witness from a
full ordinary implementation such as identity `From<Named> for Named`. A type-level
ban is simpler to state but rejects existential type arguments even when a particular
interface has an actual full implementation for them.

Recommendation: make full evidence a per-interface-bound requirement. Consider a
type-parameter shorthand only after its expansion is defined. Concrete capability is
not a promise of machine-code specialization, direct calls, or absence of existential
values nested inside a nominal type.

## Open decisions

- Opt-in versus opt-out default.
- Type-level eligibility versus full evidence for an individual applied interface.
- Whether a full ordinary implementation for an existential type may satisfy a
  concrete requirement (distinct from forwarding its hidden implementation).
- Exact syntax, shorthand expansion, and evidence forwarding through generic items.
