# T-0078: The resolver keeps a second module identity alongside compose-project's

Status: open

Severity: medium. Standards: invariant ownership (one owner per invariant); layers and contracts
(depth); comments and documentation (false module documentation).

The resolver's `ModuleId` and `Module` (`compose-resolve/src/module.rs:9-21`) mirror
`compose_project::ModuleId`, adding only the library/global module. Keeping them in step needs two
bijective maps (`compose-resolve/src/resolver.rs:45-47`, `resolver/program.rs:346-368`) checked by
assertions (`resolver/state.rs:295-314`), a placeholder `"main"` module renamed later
(`state.rs:245-266`, `program.rs:354`), and `program: Option<..>` (`state.rs:238`) that every path
now fills because `resolve()` goes through `resolve_program` (`resolver.rs:360-366`). `module.rs:4-5`
says other phases do not use these records, yet `ResolutionResult::modules` (`result.rs:163`),
`Symbol::module_id`, and `Scope::module` expose them, and `compose-types/src/check.rs:162` consumes
them.

Fix sketch: `enum ModuleRef { Global, Graph(compose_project::ModuleId) }`; remove `Module`, the two
maps, the placeholder, and the `Option`.
