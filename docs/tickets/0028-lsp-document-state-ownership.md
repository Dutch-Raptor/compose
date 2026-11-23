# T-0028: Language server `Document` has dead optional state and unguarded mutable fields

Status: open

Severity: medium. Standards: invariant ownership (mutation paths through fields; smallest owner);
comments and documentation (state the real contract).

- `Document::report` is `Option<FileCheckResult>` (`compose-lsp/src/analysis.rs:186`), documented
  as present "when checking succeeded", but it is always `Some` (`analysis.rs:291, 323`) because
  `check_file` returns a recovering report even with diagnostics. Nine branches handle the
  impossible `None` (`analysis.rs:204, 456, 481, 514, 555, 583, 721, 855, 1146`).
- `pub uri`, `pub version`, and `pub text` (`analysis.rs:178-184`) sit beside a private `source`
  whose text must equal `text` (copied at `277` and `321`).
- `Workspace::sources` is `pub(crate)` (`compose-lsp/src/workspace.rs:12`) and is used directly at
  `compose-lsp/src/lib.rs:590` and in tests, bypassing the `open_paths` bookkeeping that `update`
  and `close` maintain.

Fix sketch: make `report` non-optional; derive the text from `source.text()`; expose read
accessors for `uri` and `version`; make `sources` private behind operations such as
`files_handle()` and `build_graph(...)`.
