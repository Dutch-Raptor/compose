# Vector iteration observes live storage

Status: accepted design; implementation pending.

Standard vector iterators retain the shared vector and a cursor, checking the
current collection bounds and reading current elements when advanced. Iterator
construction does not snapshot the element list. This avoids copying a collection
solely to iterate and deliberately permits mutations through aliases to affect
subsequent reads. Structural mutation is neither prohibited by borrowing rules nor
rejected by an iterator invalidation check. The cursor is a numeric position: each
successful `next` reads the element at that position and advances by one, and
mutations do not adjust it to track element identities. Removal before the cursor
can skip an element; insertion before it can repeat one. Appended elements may be
reached, so repeated appends can prevent termination. A `next` returning `None`
leaves the cursor unchanged, allowing later growth to restore an element there.

Iterator aliases follow ordinary Compose value semantics, so aliases of a class
iterator share state. An existing iterator's `IntoIterator` conversion preserves
that state. Separate vector conversions create independent cursors, so nested loops
over a vector are independent while loops over one iterator share consumption.
A returned `None` does not require permanent exhaustion; the fused
adapter supplies permanent closure after its first `None`. In particular, a live
iterator's future results may be affected by subsequent collection changes unless
it is behind a closed fused adapter.
