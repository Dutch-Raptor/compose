# Associated types design

Status: design in progress. This document records accepted scope and decisions;
it does not describe currently supported syntax. ADR 0029 records the settled
implementation-output and existential-binding semantics.

## Accepted scope

- Associated types are outputs of a coherent implementation, determined by the target
  and applied interface arguments. Associated assignments do not distinguish otherwise
  overlapping implementations. Ordinary generic interface parameters remain available.
- Operator result types and iterator item types use associated types in the corresponding
  language contracts.
- Acceptance cases include operators on user-defined types with differing operand and
  result types, user-defined iterators consumed by `for`, and generic functions preserving
  associated type relationships. Deliver these in independently buildable stages.
- Existential interface values support fixed associated type bindings, preserving those
  equalities while hiding the implementing type. Keep the existing distinction between
  ordinary and concrete interface bounds.

## Existing implementation

- Arithmetic currently fixes operands and results to `Int`; equality already requests
  the canonical language-core `PartialEq<Rhs>` implementation.
- Checked `for` loops currently require `Vec<T>`. The native runtime `Iterator` wrapper
  is not a checked Compose iterator interface.
- Type annotations have explicit CST forms, but the shared semantic type representation
  has no associated projection. Interface and implementation bodies currently accept
  methods, with no associated type declarations or assignments.
- Enums and a checked `Option<T>` iteration protocol are not established by the current
  interface design. End-of-iteration representation needs an explicit decision.

## Open design areas

- Declaration, assignment, projection, and equality-binding syntax; name resolution
  when multiple interfaces declare the same associated type name.
- Initial support for parameterized associated types, defaults, and bounds relating
  multiple associated types.
- Required bindings on existential values, inference of omitted bindings, and dynamic
  method signatures containing associated projections.
- Iterator versus iterable contracts, the end-of-iteration result, mutation and aliasing,
  and the guarantees available to `for` and iterator combinators.
- Operator families, dispatch contracts, and interaction with ordinary method lookup
  and compound assignment.
- Projection equality and normalization in generic bodies and inference, cycles,
  implementation validation, native adapters, and symbolic type representation in HIR.
