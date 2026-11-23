# T-0103: compose-types drifts from CONTEXT.md vocabulary

Status: open

Severity: low. Standards: layers and contracts (domain vocabulary).

- The user-facing hint at `compose-types/src/diagnostics.rs:220` says "an erased value cannot
  recover access"; CONTEXT.md lists "type erasure" as a term to avoid for existential coercion.
- `member_types()` (`check/report.rs:187`, `check.rs:239`, `check/declarations.rs:318`) returns
  class field types, while CONTEXT.md separates fields from the callable-member namespace and
  `Member` itself is callable-only. Its consumer is `compose-ir/src/emit.rs:76`.

Fix sketch: reword the hint ("an interface value" or "an existential value"); rename
`member_types` to `field_types`.
