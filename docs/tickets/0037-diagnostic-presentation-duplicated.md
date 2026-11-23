# T-0037: Diagnostic projection and rendering are duplicated across hosts

Status: open

Severity: medium-low. Standards: proportionality (duplication that should be one mechanism).

- `compose-doc/src/diag.rs:360-382` nearly duplicates `compose_library::diag::write_diagnostics_to_string`
  (`compose-library/src/diag.rs:113-129`); only the color choice differs.
- The language server maps severities twice (`compose-lsp/src/analysis.rs:386-390`, `429-433`) and
  assembles "source diagnostics plus warnings" twice (`analysis.rs:284-285`, `316-317`).
- `Document::report` (`analysis.rs:411-417`) re-encodes the warnings-first order of
  `write_diagnostics` (`compose-library/src/diag.rs:29`) to mimic `compose check`
  (`compose-cli/src/check.rs:19-23`).

Fix sketch: a writer-parameterized string renderer in `compose-library`; an ordered
`presented_diagnostics()` on `FileCheckResult`; one severity-mapping function in the language
server.
