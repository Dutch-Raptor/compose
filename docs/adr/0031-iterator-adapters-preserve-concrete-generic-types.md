# Iterator adapters preserve concrete generic types

Status: accepted design; implementation pending.

Iterator adapters preserve the concrete inner iterator through generic parameters.
A chain such as `MapIter<StepByIter<VecIter<T>>, U>` may be packaged as an existential
`Iterator<Item = U>` when an interface value is required, but adapter composition
does not require an existential wrapper at each layer. This gives monomorphization
the concrete structure needed for static dispatch and later optimization, instead
of making per-adapter dynamic indirection part of the representation contract.

Near-zero adapter overhead is a long-term optimization goal. Allocation elimination
must preserve Compose's observable class identity and shared cursor state; callback
devirtualization is also needed where source callable values have structural function
types. These are compiler concerns beyond merely adding associated type syntax.
