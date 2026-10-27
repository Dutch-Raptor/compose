# Iterator adapters preserve concrete generic types

Status: accepted design; implementation pending.

Iterator adapters preserve the concrete inner iterator through generic parameters.
A chain such as `MapIter<StepByIter<VecIter<T>>, U>` may be packaged as an existential
`Iterator<Item = U>` when an interface value is required, but adapter composition
does not require an existential wrapper at each layer. This gives monomorphization
the concrete structure needed for static dispatch and later optimization, instead
of making per-adapter dynamic indirection part of the representation contract.

Adapter construction belongs to generic library extensions requiring ordinary
`I: Iterator` evidence. This preserves the concrete type of an input and also
accepts an already existential iterator by using that interface-value type as `I`.
The latter retains its existing dynamic boundary without imposing erasure on each
new adapter. Keeping constructors outside the interface's concrete method surface
lets both cases use them under Compose's existing evidence rules. Standard iterator
adapter extensions are activated by default as recorded in ADR 0032; ordinary
imports and explicit extension activation remain distinct operations.

Near-zero adapter overhead is a long-term optimization goal. Allocation elimination
must preserve Compose's observable class identity and shared cursor state; callback
devirtualization is also needed where source callable values have structural function
types. These are compiler concerns beyond merely adding associated type syntax.
