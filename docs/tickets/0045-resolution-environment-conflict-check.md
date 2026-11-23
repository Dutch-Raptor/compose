# T-0045: `resolution_environment()` bypasses the namespace conflict check

Status: open

Severity: medium. Standards: invariant ownership (check 2: constructors bypassing enforcing
operations); misuse resistance (defects masked by last-write-wins).

`ResolutionEnvironment::new` (`compose-library/src/namespace.rs:110-129`) panics when one name is
assigned different namespace roles, but the only production constructor,
`resolution_environment` (`namespace.rs:150-178`), builds the struct literal and inserts scope
bindings, types, functions, and hard-coded primitives in turn, silently overwriting earlier
entries. A native function and a native type sharing a name resolve as whichever came last.

Fix sketch: route `resolution_environment` through `new` (or a private builder that keeps the
check) and add a contract test for the conflicting-role panic.
