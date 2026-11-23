# T-0075: Argument matching returns untyped `String` errors that mix defects and diagnostics

Status: open

Severity: medium. Standards: layers and contracts (each layer defines its own error types);
misuse resistance (defects versus diagnostics).

`validate_parameters` (`compose-typeinfo/src/semantic.rs:256-289`) returns `Result<(), String>`,
and `match_arguments` (`semantic.rs:297-355`) re-validates the declaration's parameters on every
call (line 301). An invalid signature is a defect, since signatures were validated at
registration; a bad call is a user diagnostic; both come out as the same opaque string, which
becomes a user-facing message. Consumers reverse-engineer the category
(`compose-types/src/body/calls.rs:186, 204, 231-244`), discard it (`compose-types/src/solver.rs:770`),
or wrap it as `InvalidCallable(String)` and lose the path (`compose-typeinfo/src/registry.rs:750-755,
881-886`).

Fix sketch: an `ArgumentMatchError` enum (duplicate named argument, unknown name, positional after
named, too many or too few positional) and a `ParameterListError` enum; have `match_arguments`
take an already validated parameter list, for example a newtype produced by
`validate_parameters`.
