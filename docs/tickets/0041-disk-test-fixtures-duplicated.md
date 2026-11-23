# T-0041: Temporary-directory and file-URI test fixtures are duplicated

Status: open

Severity: low. Standards: proportionality (duplication).

`compose-lsp/tests/protocol.rs:267-300` (`RenameProject`, with its own percent-encoding), an
in-module test at `compose-lsp/src/workspace.rs:257-278` that re-encodes URIs instead of calling
`file_uri`, `compose-cli/tests/check.rs:5-32`, `compose-cli/tests/format.rs:8`, and
`compose-site-server/src/main.rs:207` each build temporary directories their own way, and some
do not clean up when a test panics.

Fix sketch: add one disk-fixture helper with cleanup on drop to `compose-test-support`.
