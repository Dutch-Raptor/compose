# T-0080: The resolver's result leaks its storage types and reuses compose-project's diagnostic type

Status: open

Severity: low. Standards: layers and contracts (information hiding; errors translated at seams).

- `ResolutionResult::expr_to_symbol` returns `&FxHashMap` and `lambda_captures` likewise
  (`compose-resolve/src/resolver/result.rs:258, 264`); several accessors return `&Vec<_>`
  (`result.rs:163, 181, 187, 193`). Consumers must depend on fxhash to name the types, and the
  resolver cannot change its storage without breaking them.
- `ProgramIndex::diagnostics()` returns `&[ProjectDiagnostic]` mixing cloned graph errors with the
  resolver's own linking errors (`compose-resolve/src/resolver/program.rs:755, 792-794, 843,
  1065-1070`), converted to uncoded `SourceDiagnostic`s at `program.rs:323-327`. Project-structure
  errors therefore reach users only if name resolution runs.

Fix sketch: query methods (`symbol_for(expr)`, `captures_of(lambda)`) or slices and iterators; a
resolver-owned link error type; report graph diagnostics at the seam that builds the graph.
