# T-0077: `Project`, `Target`, and `ModuleGraph` expose invariant-bearing state as public fields

Status: open

Severity: medium. Standards: invariant ownership (mutation paths bypass enforcing operations).

- `Project { pub boundary, pub manifest }` (`compose-project/src/discovery.rs:22-25`) carries a
  canonical boundary and validated nesting, yet `compose-test-support/src/lib.rs:563, 805` builds it
  by struct literal, bypassing `for_entry`.
- `ModuleGraph`'s `pub diagnostics`, `pub lookup_paths`, and `pub source_revision`
  (`compose-project/src/graph.rs:76-79`) can be edited; `is_affected_by` depends on
  `lookup_paths` being complete.
- `ModuleNode`'s fields are public (`graph.rs:15-26`); `body_node` panics on a hand-built node
  (`graph.rs:43-44`).

Fix sketch: private fields with accessors; a separately named fixture constructor such as
`Project::direct_unchecked(boundary)` that documents what the caller owes.
