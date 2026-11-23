# Repository instructions

Before writing, changing, or reviewing code, comments, or documentation, read
[CODING_STANDARDS.md](CODING_STANDARDS.md) and the chapters it names for the change.

For diffs, source windows, and search matches, use the bounded
[inspection command](scripts/README.md#bounded-inspection). Refresh the target window before patching.

## Commits

Commit requested changes in logical, independently buildable steps. Keep distinct migrations
separate from behavioral changes when they can be verified independently.
