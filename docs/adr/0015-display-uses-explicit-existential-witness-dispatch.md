# Display uses explicit existential witness dispatch

Compose output functions accept existential Display values, each pairing a concrete
value with its coherent implementation witness. The `display(self) -> String`
contract supplies user-facing formatting, including heterogeneous variadic output
and the dynamically dispatched `panic(Display) -> !` function. User classes
implement this contract explicitly rather than inheriting universal runtime repr.

Expected interface types trigger direct existential packaging; the checker records
the source type, target interface, and selected implementation for execution,
diagnostics, and hover. Bounds use where clauses. The milestone implements a
limited general interface slice rather than compiler-only Display exceptions;
full interface design, returned-Self packaging, and indirect conversions remain
deferred as described in the milestone design document.
