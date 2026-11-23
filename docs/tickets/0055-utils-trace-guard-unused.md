# T-0055: compose-utils carries an unused tracing guard and an inaccurate crate overview

Status: open

Severity: low. Standards: proportionality (dead code); comments and documentation.

`TraceFnGuard` and `trace_fn!` (`compose-utils/src/trace.rs:48-119`) have no users, and `trace_fn!`
would format its message and allocate an ID even with tracing disabled. The crate documentation
(`compose-utils/src/lib.rs:6-7`) says garbage-collected runtime types use re-exported tracing
traits and derive support; the crate has no such traits, and `trace` is debug logging.

Fix sketch: delete the guard (or make it lazy) and correct the crate documentation.
