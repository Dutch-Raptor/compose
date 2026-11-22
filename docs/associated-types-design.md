# Associated types design

Status: delivery stages 1 and 2 are implemented in the checker; later stages are pending.
This document records the agreed language model and proposed compiler integration.
ADRs 0029 through 0032 record the consequential decisions. "Existing implementation"
describes which parts of the syntax are currently supported.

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
- Projection results do not drive reverse implementation search initially. For example,
  `I::Item = Int` does not identify `I`; once known inputs or declared equalities resolve
  a projection, ordinary inference can determine variables in the resulting type.
  Reverse implementation inference may be reconsidered for demonstrated use cases.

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
- `Iterator`, `IntoIterator`, and `Option` have canonical language-core identities.
  `for` uses those contracts independently of imports and shadowing. `Option` is an
  ordinary core-defined generic enum; the selected library supplies collection
  implementations and adapter APIs.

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
concrete and erased inputs. Standard iterator adapter extensions are activated by
default in every module, prioritizing convenient composition. Ordinary imports do
not become activation directives. Under ADR 0032, an applicable inherent member wins
same-named dot or target-qualified lookup. Distinct applicable interface/extension
providers otherwise require qualification. Default and explicit activations have
equal priority; their order never chooses a provider. Providers may coexist, with
ambiguity diagnosed at lookup instead of invalidating declarations or activation.

Source generic extensions are an implementation prerequisite. Their lexical and
module activation and qualified access follow ADR 0009, with the coexistence and
lookup rules superseding its historical collision prohibitions. Generic
extension binder syntax and the internal representation of library-provided default
activations belong to the implementation design.

## Proposed compiler integration

These implementation details follow the accepted semantics and are proposed for the
final design review, rather than describing existing code.

- Give each associated declaration a role-specific typed identity and retain input
  arguments separately from associated equality bindings. Coherence and orphan checks
  continue to use implementation inputs, without treating assignments as extra keys.
- Preserve projections by target type, fully applied interface, and associated member
  identity. Extend substitution, equality, occurs checks, diagnostics, and finalization
  together so projections do not masquerade as independent inference variables.
- Check generic bodies from declared evidence and equalities. A bound `I: Iterator`
  exposes symbolic `I::Item`; it does not identify the caller's concrete iterator.
  Associated declaration bounds must be validated by implementations and available
  to callers, retaining their ordinary or concrete evidence requirements.
- Settle deferred projection obligations alongside existing body obligations, early
  enough for projected results to constrain surrounding expressions and lambdas.
  Normalize using the selected implementation and its substitutions, preserving
  implementation identity when concrete evidence weakens to dynamic evidence.
- Fixed existential bindings supply known projected types without revealing hidden
  `Self`. An occurrence of `Self::Item` alone must not trigger the restriction for
  directly returning or accepting hidden `Self`; existing member restrictions remain.
- Collect and validate associated assignments before comparing implementation method
  signatures with interface contracts. Diagnose missing, duplicate, unknown, and
  bound-violating assignments, preserving known surrounding types during recovery.
- Reject cyclic associated definition expansion rather than introducing recursive type
  aliases. This does not prohibit ordinary recursive nominal class definitions.
- Carry symbolic projections and explicit selected evidence through generic HIR.
  Resolve them for concrete MIR instances; lowering must not rerun implementation
  search. Extend native declaration metadata and adapter validation with the same
  associated contracts as source declarations.
- Operators and `for` select canonical core members. Ordinary member names, extension
  activation, imports, and shadowing cannot replace the contracts used by syntax.
  Preserve operand evaluation order and existing equality behavior.

## Proposed delivery stages

Each stage should remain independently buildable and have checks for its newly
supported behavior. Enum design and generic extension design are prerequisites for
the complete iteration surface, not prerequisites for starting associated types.

1. Add associated declarations, implementation assignments, projection syntax, and
   named equality bindings to the structured CST and typed views. Extend source and
   native metadata and typed identities, keeping input and output roles distinct.
2. Implement generic projection/equality checking and normalization, implementation
   validation, local binding inference, recovery diagnostics, and cycle detection.
3. Support fixed bindings on existential values and forwarded evidence, extend HIR/MIR
   type/evidence representation and verification, and test concrete-to-erased boundaries.
4. Introduce core arithmetic contracts with associated `Output` and migrate binary
   arithmetic and unary negation onto selected evidence. Preserve existing Int behavior.
5. Complete a separately reviewed generic enum/`Option` foundation, including the
   representation and matching needed by iteration. Signed/unsigned integer expansion
   remains outside this work.
6. Implement generic extensions, applicability queries, activation, default activation,
   and deterministic conflict handling according to the extension design.
7. Add core `Iterator`/`IntoIterator`, live vector cursors, `nth`, identity conversion,
   and `for` checking/lowering through explicit calls and `Option` branching. Execution
   validation depends on the runnable MIR backend rather than the retired evaluator.
8. Add concrete `MapIter`, `StepByIter`, and fused adapters through default-active generic
   extensions, documenting skipped callback behavior and shared state. Verify concrete
   generic chains, erased inputs, final erasure, live mutations, and stepping order.

Later optimization work can measure monomorphized chains and remove non-escaping
wrapper allocations or known callback indirection while preserving observable
aliasing and the documented adapter contracts. No immediate zero-allocation claim
is part of these delivery gates.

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
- Associated type declarations, assignments, projections, and bindings parse, resolve,
  and check. Every interface implementation assigns each declared member exactly once;
  unknown, repeated, missing, and cyclic assignments are diagnosed, and implementation
  headers cannot contain projections.
- `T::Item`, `Self::Item`, and `<T as I>::Item` lower to projections identified by target,
  applied interface, and member. Shorthand selects through the declaration's bounds and
  requires qualification when several bounded interfaces declare the member. A projection
  normalizes through its selected implementation, stays symbolic for a bounded generic
  parameter, and waits while inference determines its target; a projected result never
  selects an implementation. Implementation methods are compared with interface
  contracts after normalization.
- Function and method bounds accept bindings such as `C: Container<Item = Int>`. Bodies
  assume the equality and callers must satisfy it. Bindings on interface values and in
  implementation, interface, or extension bounds are reported as unsupported.
- HIR lowering rejects the symbolic projections that remain in generic declarations;
  carrying them through HIR/MIR belongs to stage 3.
- Enums and a checked `Option<T>` iteration protocol are not established by the current
  implementation and are prerequisites of the accepted iterator contract.
- Source extension declarations and implicit defining-scope lookup are implemented, including
  blanket extensions over bounded generic targets. Qualified extension access and explicit
  `use extension` activation remain pending.

## Final review

The interview's language-policy decisions are settled. This consolidated model and
the proposed compiler integration and delivery stages await final confirmation of
shared understanding before implementation. The general enum/`Option` design and
the remaining extension activation syntax remain explicit prerequisite work for their delivery
stages.
