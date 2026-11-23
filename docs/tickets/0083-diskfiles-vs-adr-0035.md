# T-0083: `DiskFiles` does OS path handling in compose-project, contradicting ADR 0035

Status: open

Severity: low. Standards: design process (decision records stay true); layers and contracts.

`compose-project/src/files.rs:13-61` uses `std::path::absolute`, `canonicalize`, and `std::fs`.
ADR 0035 says canonicalisation and other OS path handling live in the CLI and language-server
hosts, not in `compose-project`.

Fix sketch: move `DiskFiles` to a host-side crate, or amend the ADR with the reason it stays.
