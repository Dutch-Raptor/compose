# Associated types are implementation outputs

Status: accepted design; implementation pending.

An associated type is determined by a coherent implementation's target and applied
interface arguments. Its assignment does not distinguish implementations with the
same inputs or permit overlap. Ordinary generic interface parameters remain available,
including for user-defined contracts with generic outputs; the operator and iterator
contracts use associated types for their result and item types so those outputs do
not create competing implementations for identical inputs.

Associated type members have neither their own generic parameters nor default
definitions. Every implementation must assign each associated type explicitly.
Assignments and interface bindings may use existing generic parameters in scope,
including interface, implementation, and caller parameters. An application can be
written `Factory<T, Product = Vec<T>>`, and a nongeneric `Iterator` can have
`Item = T` in an implementation for `VecIter<T>`. Implementation parameters must
remain determined by the target and applied interface arguments; an associated
assignment alone cannot provide that determination. Member-level type families
remain outside the design. Bounds and equalities relating associated types are
supported.

Projection results do not initially drive a backwards search for implementation
inputs. A known `I::Item = Int` does not select `I`, because several implementations
can yield that type. After known inputs or declared equalities resolve a projection,
ordinary inference still applies to its resulting type. Revisit reverse inference
only for demonstrated use cases rather than making projections implicitly injective.

Interfaces with associated types support existential values with fixed associated
type bindings. Those bindings preserve the associated type equalities while the
implementing type remains hidden. This extends the existing distinction between
dynamic and concrete interface evidence without making an associated type declaration
alone restrict all interface methods to concrete dispatch. Declarations already
requiring complete types, including parameters, results, and fields, must fully
specify the associated types of their interface-value types. Locals may infer
associated bindings under the existing inference rules.
