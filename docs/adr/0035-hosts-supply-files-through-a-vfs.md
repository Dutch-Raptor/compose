# Hosts supply files through a virtual file system

Project discovery and module loading read files, so they used to read the disk
directly and identified files by canonical OS paths. That makes in-memory hosts
impossible. Hosts now supply files through a small read-only `Vfs` trait that `World`
exposes, and files are named by virtual paths: logical paths rooted at the project.
Only a host's `Vfs` maps a virtual path to a real location. Canonicalisation and
other OS path handling therefore live in the CLI and language-server hosts, not in
`compose-project`.

## Considered options

- Adding the file queries to `World` directly would make `compose-project` depend on
  `compose-library` for what is purely a file-system concern.
- Keeping disk access in `compose-project` and swapping in an in-memory copy for wasm
  was rejected: it gives one platform a special path instead of giving every host the
  same seam.

## Consequences

The trait lives in `compose-syntax` beside `VirtualPath` and `FileId`, so neither
`compose-project` nor `compose-library` gains a dependency. It is read-only until
program file I/O needs writes, and both then use the same file system. Editor
overlays and source revisions stay in `SourceStore`, layered over the host's `Vfs`.
File identities belong to a session rather than to a process-wide table, so path
lookups go through the session that owns them.
