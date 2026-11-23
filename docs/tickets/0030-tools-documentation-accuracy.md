# T-0030: Tools crates carry false documentation and undocumented private roles

Status: open

Severity: medium. Standards: comments and documentation (describe the contract the code enforces;
no roadmap; document by role, not visibility).

False or stale statements:

- `compose-lsp/README.md` (the crate documentation, via `compose-lsp/src/lib.rs:1`) says semantic
  highlighting is not implemented; the server advertises and implements it
  (`compose-lsp/src/lib.rs:70-77`, `compose-lsp/src/tokens.rs`).
- `compose-doc/src/markdown.rs:162` says a `compose` block executes in the Compose VM, which was
  retired.
- `compose-doc/src/markdown.rs:205-206` recommends `Config::no_color()` and `Config::ansi()`; the
  real names are `with_no_color` and `with_ansi`.
- `OutputBlockDiags::line_number` (`compose-doc/src/markdown.rs:146`) claims one-based lines, but
  they come from the zero-based `offset_to_line`; `compose-doc/src/lib.rs:237` asserts
  `err.line == 0` for the first line and `compose-doc-macros/src/lib.rs:33` shows the zero-based
  number to users.
- `compose-site-server/src/main.rs:6-7` carries roadmap text.

Private items whose role is not self-evident and lacks documentation:
`compose-cli/src/world.rs:14-19, 70-81` (`SystemWorld` and its two caches),
`compose-cli/src/main.rs:57-70, 118`, `compose-cli/src/format.rs:27, 135` (the `explicit` flag and
skip list of `collect`), `compose-doc/src/block.rs:11-22, 33-48, 254, 283`,
`compose-doc/src/diag.rs:330-358`, `compose-doc/src/realise.rs:414-421, 486-495`,
`compose-test-support/src/lib.rs:266, 285, 321, 385-390`.

Fix sketch: correct each statement (making `line` one-based at the `Error` construction seam, or
documenting it as zero-based) and add role comments where invariants are not self-evident.
