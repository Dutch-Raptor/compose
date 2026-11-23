# T-0108: Callers must build and fill the resolver's `ExprIdTable` before resolving

Status: open

Severity: high. Standards: invariant ownership (callers use domain operations rather than
coordinate backing storage); misuse resistance (the misuse is stopped only at rung 5, a runtime
panic).

The resolver requires that "every syntax node that will be resolved must already have an identity
in `expr_id_table`" (`compose-resolve/src/resolver.rs:69-73`; `resolver/program.rs:315-320`;
`expr_id.rs:3-5`) and panics otherwise (`resolver.rs:204-208, 276-279`). Every caller repeats the
visit-then-construct ritual: `compose-types/src/check.rs:2399-2405, 2711-2712`,
`compose-resolve/src/fixture.rs:56-59`, `compose-cli/src/main.rs:103-106` (possibly in-progress
work), and `compose-types/tests/support/mod.rs:27-48`, which allocates IDs by hand for marker spans.
Forgetting one graph source panics mid-resolution. The table also lives apart from the result it
indexes, so `FileSource` (`compose-types/src/check/report.rs:12-17`) carries the two side by side
and every downstream join needs both; changing the identity scheme touches resolve, types, the
CLI, and tests.

Fix sketch: have `NameResolver` (or `resolve_program(graph, env)`) build the table from the graph
it is given and return it inside `ResolutionResult`; keep a separately named opt-out only if
marker-based tests truly need preallocated IDs. Coordinate with T-0085.
