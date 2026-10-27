# Associated types are implementation outputs

Status: accepted design; implementation pending.

An associated type is determined by a coherent implementation's target and applied
interface arguments. Its assignment does not distinguish implementations with the
same inputs or permit overlap. Ordinary generic interface parameters remain available,
including for user-defined contracts with generic outputs; the operator and iterator
contracts use associated types for their result and item types so those outputs do
not create competing implementations for identical inputs.

Interfaces with associated types support existential values with fixed associated
type bindings. Those bindings preserve the associated type equalities while the
implementing type remains hidden. This extends the existing distinction between
dynamic and concrete interface evidence without making an associated type declaration
alone restrict all interface methods to concrete dispatch. Which bindings must be
specified and how omitted bindings behave remain open design questions.
