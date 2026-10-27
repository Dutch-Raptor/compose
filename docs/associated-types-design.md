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
  implementation assigns each member explicitly. Assignments and bindings may refer to
  existing interface, implementation, or caller parameters, as in
  `Factory<T, Product = Vec<T>>` or `Item = T` in an implementation of nongeneric
  `Iterator` for `VecIter<T>`. Implementation parameters must be determined by the
  target or applied interface arguments, not by associated assignments alone.
  Interface bounds and equality relationships remain in scope.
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
- Optimized `nth` implementations may omit callbacks for discarded items. The default
  repeated-`next` implementation does not impose a universal callback-equivalence rule.
  Standard `MapIter::nth(n)` delegates to `inner.nth(n)` and applies the mapper only
  to the returned item. Document this callback behavior, including its consequences
  for stateful mappers and mutations. Predicates needed to determine selected items
  still run. Permission to omit discarded-item mapping is an adapter contract,
  rather than permission for the compiler to drop arbitrary observable effects.
- `StepByIter` follows the current advancement order. For step `s`, its first `next`
  delegates to `inner.nth(0)`; later calls delegate to `inner.nth(s - 1)`, without
  prefetching. Its first `nth(n)` delegates to offset `s * n`, and later calls to
  `s * (n + 1) - 1`. The initial phase ends on the first attempted advancement,
  including one returning `None`, matching the current implementation. Steps are
  positive integers. Overflow handling must preserve the advancement contract
  rather than silently wrapping an offset.
- Standard vector iteration retains the vector's shared storage and a cursor. Reads
  observe live mutations and check the current bounds on advancement; construction
  does not copy the collection. Each successful `next` advances the numeric cursor
  by one, and mutation does not adjust it. Insertions/removals before it may repeat/skip
  elements; appends are visible and can prevent termination. A `next` returning `None`
  does not advance it. Each vector conversion creates an independent cursor, while
  aliases of one iterator share consumption.
- `None` need not be permanent: an iterator may resume on a later call. Supply a fused
  adapter that permanently closes after its first `None`. Fusion is not required of
  the base iterator protocol.
- The operator milestone covers binary `+`, `-`, `*`, `/`, `%` and unary negation,
  using canonical core interfaces with associated `Output` types. Preserve existing
  equality semantics. Compound assignment, comparison, indexing, and bitwise operator
  integration are separate follow-up designs.

## Concrete adapter chains

Adapters retain their inner iterator as a generic parameter. For example, a concrete
chain can have the shape `MapIter<StepByIter<VecIter<T>>, U>`, then be packaged as
`Iterator<Item = U>` where a caller requires an interface value. Construction and
composition do not require an existential at each adapter layer. ADR 0031 records
this representation decision.

The long-term goal is near-zero adapter overhead through monomorphization and
optimization. Concrete generic types make static selection possible; removing
wrapper allocations and callback indirection also requires compiler optimization
that preserves observable class identity and aliasing. The current class model is
heap allocated, and callable types are structural. This design does not claim an
immediate allocation-free or fully inlined implementation.

Adapter constructors belong to generic library extensions over `I: Iterator`.
They preserve `I` as a concrete type parameter, including when the supplied `I` is
itself an existential `Iterator<Item = T>`. Constructing another adapter does not
require recovering the original hidden implementing type or requesting concrete
evidence for the existential's own interface. This keeps `next` and `nth` on the
dynamic interface surface while letting generic adapter construction work on both
concrete and erased inputs. Extension activation still needs an explicit decision.

Source generic extensions are an implementation prerequisite. Their lexical and
module activation, qualified access, and conflict semantics follow ADR 0009 and the
existing extension design. This associated-types design does not treat ordinary
imports as extension activation or specify new generic-extension binder syntax.

## Rust reference behavior

Checked on 2026-10-27: Rust's `Map` implementation supplies `next`, `try_fold`, and
`fold`, but does not override `nth` or `advance_by`. Consequently, for a finite source
yielding `0..6` drained through `step_by(2)`, `map(f).step_by(2)` invokes `f` on all
six inputs, whereas `step_by(2).map(f)` invokes it only on `0`, `2`, and `4`. This is
an inference from the [Map implementation](https://doc.rust-lang.org/src/core/iter/adapters/map.rs.html#99-140)
and [StepBy implementation](https://doc.rust-lang.org/src/core/iter/adapters/step_by.rs.html).
The [step_by contract](https://doc.rust-lang.org/std/iter/trait.Iterator.html#method.step_by)
permits variation in when ignored elements are pulled; it does not by itself
promise that a preceding mapper's effects are omitted.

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
- Source extension declarations, including blanket extensions over bounded generic
  targets, are approved designs but are not implemented by the current item parser.

## Open design areas

- Dynamic method signatures containing associated projections, and implementation
  selection versus equality checking in generic bodies.
- Projection-driven input inference, ownership of syntax-linked iteration contracts,
  and standard adapter extension activation.
- Operator dispatch contracts and interaction with ordinary method lookup.
- Projection equality and normalization in generic bodies and inference, cycles,
  implementation validation, native adapters, and symbolic type representation in HIR.
