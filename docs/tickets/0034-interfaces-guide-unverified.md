# T-0034: The interfaces guide's Compose examples are never verified

Status: open

Severity: low. Standards: testing (documented behavior needs test evidence).

`compose/src/language/interfaces.rs:1` includes `docs/interfaces.md`, which has six `compose`
fences, with plain `include_str!` instead of `compose_doc!`, so none of its examples is checked.
The sibling chapters use `compose_doc!`.

Fix sketch: route the file through `compose_doc!` or a build-time `transform_markdown`, after
T-0022 makes generated documentation tests verify their examples.
