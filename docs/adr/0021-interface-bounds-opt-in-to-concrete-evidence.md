# Interface bounds opt in to concrete evidence

Status: accepted.

Compose's ordinary `where T: I` bound guarantees only the dynamic members of the
applied interface. `where T: concrete I` explicitly requires the complete
implementation contract, including concrete members. Attach this requirement to
the individual interface bound rather than classifying the entire type parameter;
generic bodies declare the stronger requirements they need rather than silently
inferring stronger public contracts. This keeps ordinary forwarding functions
usable with existential values and makes concrete operations explicit.

An existential's forwarded implementation witness supplies only dynamic evidence,
even if all its interface members are currently dynamic. A concrete bound expresses
intent to call concrete members through type-directed implementation selection;
adding such members later does not change the bound's dispatch requirement. An ordinary
full implementation of a different applied interface for the existential type
itself may satisfy a concrete bound. The identity blanket `From<Named> for Named`
is one such example. The existential's own applied interface is reserved for
forwarding, preventing a competing full implementation from changing its meaning.
Concrete evidence is therefore not a blanket prohibition on existential type
arguments or nested existential fields. Missing-evidence diagnostics state that
an ordinary bound "guarantees only its dynamic members" and suggest strengthening
the particular bound. Type-parameter-wide concrete shorthand is not adopted.

Static dispatch means type-directed implementation selection, not a guarantee of
direct machine-code calls or specialization. Dynamic operations inside the selected
implementation remain possible. No default warning is emitted when an interface
currently has no concrete members; record an optional advisory lint for later.
