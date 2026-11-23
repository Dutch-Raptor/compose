# T-0053: Diagnostic rendering panics on unavailable files and hard-codes a CLI command

Status: open

Severity: low. Standards: misuse resistance (assertion messages state invariants); layers and
contracts (a host decision leaks into language core).

- `write_diagnostics_to_string` (`compose-library/src/diag.rs:124-125`) uses
  `.expect("failed to write diagnostics")`, and `World::source` failures all map to
  `FileMissing` (`compose-library/src/world.rs:311-316`), so a diagnostic labelled in a file the
  host cannot load panics with a message that names the operation, not the invariant.
- Every rendered diagnostic says "try `compose explain {}`" (`diag.rs:63-67`), including output
  shown by the language server and the playground.

Fix sketch: return the `Result` or render without a snippet (or state the invariant "every
labelled span names a file the World can load"); let the host supply the explain hint.
