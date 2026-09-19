# Preserve partial types and propagate originating errors

Compose must remain useful during development while a program contains errors.
Typing preserves known types and structure, representing only unavailable parts as
Unknown associated with a recorded originating diagnostic. Dependent requirements
blocked by those parts propagate the existing cause instead of emitting cascades;
independently checkable mismatches still produce errors. A bad argument does not
erase a callee's known return type. Type tables and downstream IR remain available
for tooling, while successful checking remains a separate condition for executable
compilation. Recovery is a property of the type model rather than a collection of
diagnostic suppression exceptions.

A partially blocked structural equality retains inference justified by its known
components unless a concrete conflict rejects the whole equality. Missing types
owned by one originating definition share one annotation diagnostic while remaining
distinct type holes. These choices preserve useful information and minimize
annotations without pretending that blocked requirements were proved.

An inference variable compared with Unknown records an error dependency without
being permanently bound to Unknown. Later known constraints can still determine
that variable, including components inside a known structure; the original
unavailable value and its diagnostic remain. This permits ordinary equality to
recover useful types for both branch results and generic calls, without consulting
the constraint's origin to choose different solving rules.
