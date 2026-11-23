# T-0036: Package-manifest discovery is reimplemented with different semantics

Status: open

Severity: medium. Standards: layers and contracts (change amplification; depth); proportionality.

The `"compose.toml"` literal and "nearest ancestor with a manifest" logic appear in four crates:
`compose-project/src/discovery.rs:43-55, 92` (`Project::for_entry` rejects nested packages and
canonicalizes), `compose-format/src/config.rs:16, 29, 289-299, 310` (`package_directory` picks the
nearest manifest without canonicalizing), `compose-lsp/src/workspace.rs:72-80`, and
`compose-cli/src/format.rs:150-151`. `Vfs::is_file` (`compose-syntax/src/vfs.rs:546-548`) turns I/O
errors into `false`, so an unreadable manifest silently yields default formatter options.

Inside a nested package `compose fmt` uses the inner manifest while compilation rejects the tree,
and renaming the manifest needs edits in four crates. `docs/formatter-design.md:137-139` explains
why the formatter avoids full project validation, not why the shared primitive is duplicated.

Fix sketch: `compose-project` owns the manifest file name and a `package_root(files, path)`
primitive that surfaces I/O errors; the formatter, CLI, and language server call it
(`compose-format` may depend on `compose-project` under the layer map).
