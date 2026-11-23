# T-0102: Reserved-forwarding coherence errors are reported at an arbitrary implementation

Status: open

Severity: low. Standards: design process (a known flaw worked around without a ticket).

`compose-types/src/check.rs:2475-2516` reports the conflict at `declarations.implementations.last()`;
its documentation admits the coherence result "does not retain the particular source
declaration". Users get an error located at an unrelated `impl`.

Fix sketch: have `compose_typeinfo::coherence::reserved_conflicts` return the implementation IDs
involved and map them to spans through the implementation sources.
