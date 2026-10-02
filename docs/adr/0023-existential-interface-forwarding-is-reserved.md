# Existential interface forwarding is reserved

Status: accepted.

Reserve the implementation relationship between an existential `I<Args>` type and
that same applied interface for forwarding to the value's packaged witness. Reject
a competing ordinary implementation for the exact pair rather than allowing a
stronger generic bound to select different behavior for the same member. When
concrete evidence is weakened, preserve the selected implementation identity.

An existential type may still implement other applied interfaces with full evidence,
including the identity blanket `From<I<Args>> for I<Args>`. A nominal wrapper may
deliberately provide a different implementation of the forwarded interface.

Reject declarations that induce conflicting full evidence through conditional
templates, not merely direct implementations of the reserved pair. In particular,
From<Into<Target>> for Target is invalid because the Into blanket would construct
that forbidden evidence. Keep the blanket law; do not introduce exclusions,
specialization, or priority. Check the combined graph, including native and multi-step
derivations, separately from ordinary pairwise overlap. If bounded symbolic analysis
cannot establish coherence, report that limitation and reject the graph rather than
treating search exhaustion as safety. Newly added prerequisites can therefore expose
an induced conflict even when their own implementation patterns do not overlap.
