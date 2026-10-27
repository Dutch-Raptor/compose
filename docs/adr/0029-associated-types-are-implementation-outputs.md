# Associated types are implementation outputs

Status: accepted design; implementation pending.

An associated type is determined by a coherent implementation's target and applied
interface arguments. Its assignment does not distinguish implementations with the
same inputs or permit overlap. Ordinary generic interface parameters remain available,
including for user-defined contracts with generic outputs; the operator and iterator
contracts use associated types for their result and item types so those outputs do
not create competing implementations for identical inputs.

Associated types may have their own type parameters. Implementation selection
determines the family definition; the member's arguments apply that definition,
without selecting another implementation. Associated type defaults and bounds,
including equalities relating associated types, are also in scope.

Interfaces with associated types support existential values with fixed associated
type bindings. Those bindings preserve the associated type equalities while the
implementing type remains hidden. This extends the existing distinction between
dynamic and concrete interface evidence without making an associated type declaration
alone restrict all interface methods to concrete dispatch. Declarations already
requiring complete types, including parameters, results, and fields, must fully
specify the associated types of their interface-value types. Locals may infer
associated bindings under the existing inference rules. The representation of
complete generic family bindings remains an open design question.
