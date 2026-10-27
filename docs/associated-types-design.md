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
- Associated type members have no generic parameters or defaults of their own. Every
  implementation assigns each member explicitly. Assignments may refer to interface-level
  type parameters, as in `Factory<T, Product = Vec<T>>`. Use of other existing binders
  needs clarification. Interface bounds and equality relationships remain in scope.
- Interface-value types in declarations already requiring complete annotations, such as
  parameters, results, and fields, must fully specify their associated types. Locals
  may infer associated bindings using the ordinary local inference rules. A projection
  from a bounded generic parameter can remain symbolic in a complete declaration.

## Accepted syntax

- An interface declares `type Item;`; an implementation assigns `type Item = Int;`.
- Projections use `Self::Item` or `T::Item` when unambiguous, and
  `<T as Iterator>::Item` for explicit interface qualification.
- Interface bindings use `Iterator<Item = Int>` or `Add<Rhs, Output = Result>`.
- Ambiguous shorthand projections require qualification rather than selecting a
  declaration by lookup order.
- Member-level families such as `type Product<T>;` and defaults such as
  `type Product = Self;` in an interface are outside the design. A matching assignment
  in an implementation is still valid.

## Accepted language integration

- Separate `Iterator` from `IntoIterator`. The latter obtains an iterator for `for`,
  with an identity implementation for existing iterators. Conversion does not imply
  ownership transfer. Iterators follow ordinary value semantics: aliases of a class
  iterator share state, and conversion of an existing iterator preserves its cursor.
- `Iterator::next(self)` returns `Option<Self::Item>`. Enum and `Option` support is an
  explicit prerequisite, to be designed separately rather than bypassed with a
  different iterator exhaustion protocol.
- `Iterator::nth` is a member with an overridable default implementation that advances
  through `next` to the requested item. Implementations may inherit this body; the
  method is part of the contract. It uses a zero-based nonnegative `Int` relative to
  the current cursor, consuming skipped items and the returned item. An overrun
  consumes available items until `None`; negative arguments fail before advancement.
  Signed/unsigned integer types and related literal inference changes are out of scope.
- Standard vector iteration retains the vector's shared storage and a cursor. Reads
  observe live mutations and check the current bounds on advancement; construction
  does not copy the collection. Index behavior under insertions/removals needs detail.
- `None` need not be permanent: an iterator may resume on a later call. Supply a fused
  adapter that permanently closes after its first `None`. Fusion is not required of
  the base iterator protocol.
- The operator milestone covers binary `+`, `-`, `*`, `/`, `%` and unary negation,
  using canonical core interfaces with associated `Output` types. Preserve existing
  equality semantics. Compound assignment, comparison, indexing, and bitwise operator
  integration are separate follow-up designs.

## Existing implementation

- Arithmetic currently fixes operands and results to `Int`; equality already requests
  the canonical language-core `PartialEq<Rhs>` implementation.
- Checked `for` loops currently require `Vec<T>`. The native runtime `Iterator` wrapper
  is not a checked Compose iterator interface.
- Type annotations have explicit CST forms, but the shared semantic type representation
  has no associated projection. Interface and implementation bodies currently accept
  methods, with no associated type declarations or assignments.
- Enums and a checked `Option<T>` iteration protocol are not established by the current
  implementation and are prerequisites of the accepted iterator contract.

## Open design areas

- Use of existing generic binders in associated assignments and interface bindings.
- Dynamic method signatures containing associated projections, and implementation
  selection versus equality checking in generic bodies.
- Live cursor positions under mutation, multiple iteration, callback effects of
  optimized `nth`, and the adapter surface on concrete and existential iterators.
- Operator dispatch contracts and interaction with ordinary method lookup.
- Projection equality and normalization in generic bodies and inference, cycles,
  implementation validation, native adapters, and symbolic type representation in HIR.
