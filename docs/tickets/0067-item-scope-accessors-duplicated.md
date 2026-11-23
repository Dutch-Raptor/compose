# T-0067: Item-container accessors are copied across three AST views with inconsistent names

Status: open

Severity: low. Standards: proportionality (parallel structures); layers and contracts (domain
vocabulary).

`ModuleContents` (`compose-syntax/src/ast/module.rs:21-44`: `imports`, `functions`, `classes`, ...),
`CodeBlock` (`compose-syntax/src/ast/atomics.rs:63-90`: `imports`, `items`, `classes`, ...), and
`Lambda` (`compose-syntax/src/ast/func.rs:13-64`: six copies of
`children().skip_while(!= Arrow).filter_map(cast)`) each implement "declarations in this lexical
item scope", calling functions `functions()` in one view and `items()` in the others. Consumers
special-case each container (see the six identical `collect()` chains that feed `resolve_code`,
T-0086).

Fix sketch: one `ItemScope` view or trait, named after the CONTEXT.md lexical item scope, returned
by each container.
