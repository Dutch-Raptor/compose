# T-0029: The `compose` book crate exposes compiler crates twice and teaches embedding through a fixture

Status: open

Severity: medium. Standards: layers and contracts (re-exporting a whole dependency crate is
leakage unless the layer is its adapter); comments and documentation (teach the normal entry
points; promise only provided behavior).

- `compose/src/lib.rs:173-182` re-exports five `compose_*` crates `#[doc(hidden)]`, and
  `compose/src/implementation/mod.rs:8-17` re-exports the same five `#[doc(inline)]`. The crate
  documentation's examples use the hidden paths (`compose/src/lib.rs:56-61, 135, 153`).
- The "Checking a complete program" example (`compose/src/lib.rs:153-161`) uses
  `compose_test_support::TestWorld`, a dev-dependency, and its `graph` field, which a real
  embedder cannot follow.
- `compose/src/lib.rs:6-12` advertises garbage collection and "Portable: runs on any platform"
  although execution is unavailable (`compose/src/embedding/mod.rs:13-14`).

Fix sketch: choose one facade (`compose::implementation::*` or curated root re-exports) and remove
the other; rewrite the embedding example against a documented world and `check_file`; bring the
feature list in line with what exists.
