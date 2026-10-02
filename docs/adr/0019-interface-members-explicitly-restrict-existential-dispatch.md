# Interface members explicitly restrict existential dispatch

Status: accepted.

Compose permits interfaces to support static use independently of existential use.
Associated functions remain static operations and do not themselves disqualify an
interface from existential use. Receiver members incompatible with existential
dispatch require an explicit static-use restriction for the interface to support
existential values; Compose does not silently omit such members. Restricted members
remain available on concrete types and bounded type parameters, and attempted
existential calls explain the restriction. Nonreceiver `Self` parameters must have
explicit syntax exposing their requirement for the same concrete implementing type;
the restriction is spelled `concrete fn` and its absence is a declaration error.
Receiver methods returning `Self`, including nested occurrences, require the same
marker. Associated functions and generic methods require the explicit marker too.
Automatic existential packaging of returned `Self` is deferred, avoiding a commitment to result-type
transformation and runtime adaptation in this milestone.

Compose deliberately retains mixed interfaces rather than moving the restriction to
`concrete interface`: existential callers can use the dynamic subset, while concrete
and bounded generic callers with sufficient evidence can use the complete contract.
This prioritizes useful mixed contracts over making every existential value
automatically satisfy the full generic interface bound. ADR 0021 defines the
ordinary versus concrete evidence requirements.
Async-context diagnostics provide prior art for explaining the restriction and its
remedies; adding a caller modifier alone does not recover an existential's hidden type.

Default method bodies are checked against the full contract and instantiated with
the implementing type and evidence. A dynamically callable default may call a
concrete member internally without imposing the restriction on its external caller.
