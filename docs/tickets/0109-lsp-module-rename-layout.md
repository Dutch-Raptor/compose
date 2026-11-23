# T-0109: The language server's module rename re-implements compose-project's module file layout

Status: open

Severity: high. Standards: layers and contracts (information hiding; change amplification).

compose-project loads a child module from `name.cmps` or `name/mod.cmps` and tracks directory
ownership in `ModuleNode::directory` (`compose-project/src/graph.rs:281-310`). `module_renames`
(`compose-lsp/src/analysis.rs:708-800`) decides on its own when a module is external, whether it
uses the flat or directory layout (`directory.with_extension("cmps")`), and that an inline module
with external descendants owns a lookup directory, and then computes file moves from those
decisions. Changing or extending the loading rule leaves rename producing moves that break
loading, and nothing fails at compile time.

Fix sketch: have `ModuleGraph` expose the resources a module owns, or a
`rename_resources(ModuleId, new_name)` plan; the language server applies the plan and checks for
collisions.
