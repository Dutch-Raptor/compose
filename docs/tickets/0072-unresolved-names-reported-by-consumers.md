# T-0072: Unresolved names become diagnostics in three consumers, and E0011 never reaches production

Status: open

Severity: medium. Standards: layers and contracts (information leakage, change amplification);
testing (fixtures match production).

`ResolutionResult::unresolved_symbols` (`compose-resolve/src/resolver/result.rs:187`) exposes raw
records, and each consumer builds "unresolved symbol `{name}`" itself:

- `compose-resolve/src/fixture.rs:62-67` sets `E0011_UNBOUND_VARIABLE`.
- `compose-types/src/check.rs:2452-2458` sets no code and silently skips a record without a span.
- `compose-cli/src/inspect.rs:27-33` sets no code and panics on a record without a span (possibly
  in-progress work).

Staged tests assert a code that production never emits, and message, code, and the missing-span
policy drift independently.

Fix sketch: one resolve-owned operation that turns an unresolved record into a `SourceDiagnostic`
with E0011, or have the resolver report it into its sink directly; delete the three copies.
