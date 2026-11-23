# T-0021: Lambda capture-local layout is an unstated cross-file convention

Status: open

Severity: low. Standards: layers and contracts (a consumer relies only on the contract).

`compose-ir/src/emit/hir/lambda.rs:86-96` allocates a lambda's captures as its first locals, and
`compose-ir/src/emit/hir.rs:836` assumes `LocalId::from_index(capture_index)`. Neither side states
the convention, so changing local allocation in the lambda emitter silently misbinds captures.

Fix sketch: have `emit_lambda` return or record the capture-to-local map and have
`emit_lambda_value` consume it.
