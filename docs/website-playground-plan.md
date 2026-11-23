# Website and playground plan

The Compose website starts with an in-browser playground that runs the compiler
and language server as wasm. This plan records what was agreed and the order of
work. It supersedes the recommendations in the
[research note](website-playground-research.md), which keeps the evidence.
Decisions that bind work beyond the website are recorded in
[ADR 0034](adr/0034-world-owns-host-services.md),
[ADR 0035](adr/0035-hosts-supply-files-through-a-vfs.md) and
[ADR 0036](adr/0036-language-tooling-is-transport-free.md).

## Principle

Compose embeds in any Rust host, including `wasm32-unknown-unknown`, with several
independent sessions in one process. Every host service goes through `World`.

## Milestone 0: embedding foundation

Native work, each step independently buildable and tested without wasm.

1. **Virtual file system.** A read-only `Vfs` trait in `compose-syntax` beside
   `VirtualPath`, with `read`, `kind` (file or directory) and `list`. `World`
   exposes it as `files()`. `compose-project` discovery and module loading go
   through it, and `SourceStore` layers overlays and revisions over it.
2. **Virtual paths.** `VirtualPath` becomes a logical, `/`-separated path rooted at
   the project. `canonicalize`, `absolute` and `try_exists` move out of
   `compose-project`'s `identity()` into the CLI and language-server `Vfs`
   implementations, as do the language server's disk probes during module rename.
3. **Session-owned file identities.** A per-session source database owns file
   identities and their paths and releases them when dropped. Path lookups go
   through the session that owns the identity. `compose_format::format` stops
   allocating fake identities. Needs its own design note before implementation,
   because it touches every global `FileId::path()` lookup.
4. **Non-leaking library.** Building a `Library` no longer leaks native scopes;
   the `Library` owns them. Process-wide 64-bit identity counters stay.
5. **Clock.** `World` gains one monotonic clock returning a `Duration`. The
   collector's `gc_duration` is removed; the runtime times collection if it needs
   to. Opt-in tracing stays disabled where no clock exists.
6. **Transport-free language server.** `compose-lsp` becomes a library around a
   `Session` that takes a message and returns outgoing messages. The stdio server
   becomes `compose lsp` in the CLI, the standalone binary is removed, and the Zed
   extension launches `compose lsp`.
7. **Cleanup.**
   - Release profile adds `strip = true` and `panic = "abort"` once nothing is
     found to rely on catching panics.
   - Remove the unused `parking_lot` dependency from `compose-cli`.
   - `compose-test-support` becomes a dev-dependency only, and the `fixture`
     re-exports become test-only.
   - Delete the unused `compose_library::diag::print_diagnostics` and
     `Span::resolve_path`.
   - CI triggers on `main` rather than `master`.
8. **Semantic tokens.** `compose-lsp` implements `textDocument/semanticTokens`
   from one compiler-owned classifier. A `compose highlight` command renders code
   blocks for the site with the same classifier.

## Milestone 1: the playground

- **Wasm.** A `compose-wasm` cdylib built for `wasm32-unknown-unknown` with one
  pinned `wasm-bindgen` version. It wraps the language-server `Session` and a
  `PlaygroundWorld` whose clock and `Vfs` come from JavaScript.
- **Worker.** The session runs in a module Web Worker and exchanges JSON-RPC
  strings with the page over `postMessage`. Bursts of edits are coalesced, and a
  trapped worker is restarted with the open documents replayed.
- **Editor.** CodeMirror 6 with `@codemirror/lsp-client`, plus small extensions for
  code actions, prepare-rename and semantic tokens. Optional Vim mode through
  `@replit/codemirror-vim`, saved locally, with Compose ex commands such as `:fmt`.
- **Scope.** One file: diagnostics, hover, completion, definition, rename,
  formatting, quick fixes, error-code explanations, examples, and share links in the
  URL fragment. No execution and no multi-file projects.
- **Site.** Astro in `web/` (pnpm) produces static output. A Rust
  `compose-site-server` (axum) serves it with cache, compression and security
  headers, and serves rustdoc at `/api/`.
- **Hosting.** One Fly app in `ams` with one machine always running, deployed by
  GitHub Actions on push to `main` after the wasm size budget, Playwright and axe
  checks pass. The domain is a `*.fly.dev` name for now. The GitHub Pages docs
  deploy retires once the Fly site is live.
- **Repo layout.** `compose-wasm` and `compose-site-server` are workspace members
  outside `default-members`. The `Dockerfile` and `fly.toml` sit at the repo root.
  `sites/` stays untracked scratch.

## Design system

Built new; nothing is inherited from the inference explainer. Two or three
throwaway visual directions for the playground screen come first, and the chosen
one becomes primitive, semantic and component tokens as hand-written CSS custom
properties, with light and dark themes from the start, WCAG 2.2 AA, and self-hosted
fonts. Components are built as the playground needs them.

## Status and deviations

Milestones 0 and 1 are built on the `typed-ir` branch. Where the result
differs from the plan above:

- **Virtual paths (step 2).** Canonicalization moved into the host's `Vfs`, but
  the disk host still names files by absolute OS paths rather than paths rooted
  at the project, and `Vfs` takes `&Path` rather than `&VirtualPath`. The
  playground is unaffected because it reads no files.
- **File identities (step 3).** Identities keep one process-wide numbering, but
  each `FileTable` and each `Source` holds a lease, and released numbers are
  reused; see the [design note](file-identity-design.md). Path lookups from a
  bare `FileId` still work, which kept the change small.
- **Non-leaking library (step 4).** Native adapters are interned once per
  process instead of leaked per `Library`, so memory is bounded by the program
  rather than by how many libraries a host builds.
- **Semantic tokens (step 8).** The classifier reads only syntax. Where syntax
  cannot tell a type from a module, letter case decides.
- **Playground world.** The wasm session reads no files and no clock, so no
  `PlaygroundWorld` exists yet. It arrives with the Run milestone, when the
  interpreter needs a clock.
- **Explaining error codes.** Every code in the compiler output, and every
  `compose explain` hint, opens that code's explanation in the output pane.
  `compose explain --format json` renders the explanations to HTML at build
  time, so the wasm module does not carry the Markdown pipeline.
- **Design system.** The Workbench direction was chosen: cool slate surfaces, a
  teal accent, and an always-dark terminal beside the editor that shows the
  compiler's report exactly as `compose check` prints it, served by the
  `compose/diagnosticReport` request. Every header, location, and gutter line
  number in it links back to the source. The prototypes are on the
  `prototype/playground-design` branch.
- **Deployment** is configured but has not run: it needs the Fly app created,
  the `FLY_API_TOKEN` secret, and a push to `main`. The GitHub Pages docs deploy
  stays until then.

## Later milestones

- **Stored snippets.** Short links stored in SQLite on a Fly volume, with backups.
- **Multi-file playground.** Modules through the in-memory `Vfs`.
- **Run.** The MIR interpreter in the worker, using the `World` clock and in-memory
  file I/O, with `Worker.terminate()` as the hard stop.
- **Documentation and tutorial site.**
