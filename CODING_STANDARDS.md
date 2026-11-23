# Coding standards

This index and the chapters it links are the single source of truth for how code in this
repository is written and reviewed. Automated checks (rustfmt, Clippy, and
[`scripts/check.ps1`](scripts/README.md)) cover mechanical style; these chapters cover what
those checks cannot.

When writing or reviewing a change, read every chapter whose trigger the change meets and apply
its review checks.

## Chapters

- [Layers and contracts](docs/standards/layers-and-contracts.md): typed identifiers, levels of
  abstraction, and readability. Read for any code change.
- [Invariant ownership](docs/standards/invariant-ownership.md): read when a change adds or
  alters state that must stay consistent, or an operation that mutates it.
- [Compiler phase contracts](docs/standards/compiler-phases.md): read when a change adds or
  alters a semantic fact that one compiler phase produces and another consumes.
- [Comments, documentation, and workflow terminology](docs/standards/comments-and-docs.md):
  read when a change writes or alters comments, documentation, lint suppressions, TODOs, or
  identifiers named for a workflow role.
