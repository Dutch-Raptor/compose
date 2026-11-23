# T-0023: Language server loses document sync when analysis fails mid-update

Status: open

Severity: high. Standards: invariant ownership (correlated state updated together; rejected
operations preserve earlier state); misuse resistance (code reachable from user input returns
diagnostics).

`Workspace::document` (`compose-lsp/src/workspace.rs:40-46`) installs the source overlay with
`self.update(&uri, &text)?` and then calls the fallible `Project::for_entry`, `targets`, and
`ModuleGraph::build`. A user mistake such as a nested `compose.toml` makes discovery fail
(`compose-project/src/discovery.rs:46-50, 91-96`). In `didChange` (`compose-lsp/src/lib.rs:625-656`)
and `didOpen` (`612-623`) the `?` then returns before `self.documents.insert`, so the server keeps
the old text and version while the overlay and the client hold the new text. The next
incremental edit applies to stale text and either silently diverges or fails with "invalid edit
start". `rename_files` (`lib.rs:594-601`) clears `documents` and then uses `?` inside its rebuild
loop, so one failing document drops every later open document until it is reopened. The user's
project mistake reaches only `window/logMessage` (`lib.rs:156-166`), never a diagnostic.

Fix sketch: give one owner (for example a `Workspace` that also holds the open documents) the
operation "apply edit and reanalyze", committing text and overlay together and falling back to
isolated analysis when project discovery fails; publish project and graph errors as diagnostics;
build the new state in `rename_files` before replacing the old.
