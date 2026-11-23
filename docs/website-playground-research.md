# Website and playground research

Research date: 2026-11-23. Repo state: `typed-ir` @ 70e6a23401a300d8e196c30841f93c9910a25bdc
(working-tree edits excluded; experiments used a `git archive` snapshot). Re-checked at
`typed-ir` @ 16c539a: the four later commits touch only `compose-syntax`, `compose-resolve`,
`compose-types` and `docs/incremental-analysis-plan.md`, with no dependency, `World`, LSP,
project or formatter changes, so the findings below still hold. Line numbers are valid at 16c539a.

This note covers a public website for Compose with an in-browser playground. The playground
comes first. It assumes the browser runs a wasm build of the compiler and language server. Each
section separates what the sources say from **Compose implications**. Inferences are labelled.
Version and size facts were checked on the research date.

## 1. Context and constraints

- Programs cannot be executed yet. Execution waits on the typed-IR runtime, and the CLI offers
  `check`, `infer`, `fmt` and `explain` ([README.md](../README.md)). The plan's Milestone 4
  interpreter "owns an `Execution` and supports budgets, yielding, and suspended external calls".
  Milestone 5 restores the CLI execution surfaces
  ([typed-ir-plan.md](typed-ir-plan.md#milestone-4-mir-interpreter)).
- The language server is synchronous. It is built on `lsp-server`
  (`compose-lsp/src/lib.rs` `run(connection: &Connection)`), and `main.rs` uses
  `Connection::stdio()`. `Server::request(&self, Request) -> Response` is already pure.
  Notifications publish diagnostics through `connection.sender`. Positions are UTF-16
  (`position_encoding: UTF16`, conversion in `compose-lsp/src/positions.rs`).
- The server supports diagnostics, hover, definition, completion (trigger `.`), references,
  rename with prepare, formatting, quick-fix code actions and `didRenameFiles`. Semantic
  highlighting is not implemented ([compose-lsp/README.md](../compose-lsp/README.md)).
- Documents that are not files already avoid the filesystem. `Workspace::document` takes the
  linked multi-file path only when `is_file(&uri)`. Any other URI goes to `Document::new`, which
  calls `compose_types::check_file`. The test `virtual_uris_never_access_filesystem`
  (`untitled:example`) pins this behaviour (`compose-lsp/src/workspace.rs`).
- `compose-format::format(text, Options)` is pure. `options_for_path` in
  `compose-format/src/config.rs` reads `compose.toml` with `std::fs`.
- `World` (`compose-library/src/world.rs`) is the host boundary. It provides
  `diagnostic_policy`, `entry_point`, `source`, `library`, `write`, `read`, `with_io`, `name` and
  `related_source`. It has nine implementors: `compose/src/lib.rs:68` `ExampleWorld`,
  `compose-cli/src/world.rs:99` `SystemWorld`, `compose-library/src/diag.rs:747` `TestWorld`,
  `compose-lsp/src/analysis.rs:104` `EditorWorld`, `compose-test-support/src/lib.rs:857/894`, and
  `compose-types/tests/{ast.rs:32, recovery_corpus.rs:372, support/mod.rs:142}`.
- ADR 0024 says the formatter uses the compiler's lossless tree, and that the tolerant
  Tree-sitter grammar "does not provide the same authoritative structure"
  ([0024](adr/0024-formatter-uses-the-compiler-syntax-tree.md)). `tree-sitter-compose` calls
  itself "a tolerant editor grammar, not a replacement for compose-syntax". It feeds Zed
  (`editors/zed`).
- Incremental analysis Milestone 10 makes the LSP apply `didChange` through `Source::edit` and
  republish only changed diagnostics. The playground gets this for free if it reuses the LSP
  session ([incremental-analysis-plan.md](incremental-analysis-plan.md#milestone-10-tooling)).
  The LSP plan warns that "compiler data may be thread-confined"
  ([lsp-completion-plan.md](lsp-completion-plan.md#main-implementation-risks)). A
  single-threaded wasm worker fits that.
- CI: `.github/workflows/rust.yml` triggers on `push: branches: [ master ]` while the default
  branch is `main`. *Inference:* push-triggered CI therefore does not run on `main`.
  `.github/workflows/docs.yml` deploys rustdoc to `gh-pages` with
  `JamesIves/github-pages-deploy-action@4.1.8` and `clean: true`, and adds a meta-refresh index
  page.
- `sites/` already holds an untracked, separate git repo (`sites/compose-inference-explainer`)
  whose CSS this note uses as a design starting point (§9). Web code for this project should not
  go under `sites/`.

## 2. Wasm readiness audit

### What was run

- `cargo check --target wasm32-unknown-unknown` **was run** with a scratch `CARGO_TARGET_DIR`.
  It passes for `compose-syntax`, `compose-library`, `compose-resolve`, `compose-types`,
  `compose-format`, `compose-project` and `compose-lsp` (lib and bin). `wasm32-wasip2` also
  passes. **There are no compile-time blockers.**
- A scratch `cdylib` probe crate was built for `wasm32-unknown-unknown` and run under Node with a
  panic hook. Its exports exercised check, format, overlay, project, graph, trace, an LSP session
  and `SystemTime`.

### What the platform says

- On `wasm32-unknown-unknown`, much of `std` is stubbed. Filesystem calls return errors, threads
  cannot be spawned, and time APIs panic
  ([rustc platform support](https://doc.rust-lang.org/rustc/platform-support/wasm32-unknown-unknown.html)).
  The probes confirmed that `Instant::now()` and `SystemTime::now()` trap.
  `UNIX_EPOCH + Duration` works. `Instant` has no constructor other than `now`. *Inference:* a
  host clock has to be expressed as `Duration` values, not as `Instant`.

### Blockers, found at runtime

| # | Finding | Severity for Milestone 1 | Fix (aligned with decisions D1 and D2) |
|---|---|---|---|
| B1 | `lsp-server::Connection` initialize and shutdown use `recv_timeout`, which calls `Instant::now` and traps ([lsp-server source](https://raw.githubusercontent.com/rust-lang/rust-analyzer/master/lib/lsp-server/src/lib.rs)). The blocking `for message in &connection.receiver` loop also cannot run inside a worker. Patching only a scratch copy to an untimed `recv()` ran a full initialize, didOpen, diagnostics, hover and formatting session. | **Blocker** | Split `compose-lsp` into a transport-free `Session`: `initialize(params) -> InitializeResult` and `handle(Message) -> Vec<Message>` (outbox). `run()` keeps `lsp-server` for stdio. The wasm build never links `Connection`. |
| B2 | Multi-file analysis fails. `SourceStore::load/contains/refresh`, `Project::for_entry` and `ModuleGraph::build` return "operation not supported on this platform", because `identity()` uses `std::path::absolute`, `try_exists` and `canonicalize`, and loading uses `read_to_string`. | Not for single-file M1. **Blocker** for multi-file (M2). | D2: an in-memory source backend in `compose-project`. Virtual roots get lexical identity, `contains` and `load` are served from memory or overlays, and a `Project` can be built for a virtual root without discovery. `Workspace::is_file` asks the store instead of `Path::is_file`. Optionally put `discovery.rs` and `options_for_path` behind an `fs` feature. |
| B3 | `compose-utils/src/trace.rs:63` calls `Instant::now()` only `if enabled`. `ENABLE_TRACE` is set only in `compose-cli/src/main.rs`. The probe traps only with tracing turned on. | Not a blocker | Leave tracing off in wasm. `println!` goes nowhere on wasm32-unknown-unknown anyway. Later, a host can install a trace sink (clock plus writer). `trace.rs` sits below `compose-library` and cannot see `World`. |
| B4 | `compose-library/src/gc/clean.rs:18` `Heap::clean` times itself with `Instant::now()`. Nothing outside the gc module and its doctests calls it. | Not for M1. **Blocker** for Run. | D1: the heap should not read time. The runtime (the MIR `Execution`, which holds the `World`) measures around a collection with `World`'s clock and hands the `Duration` to `CollectionStats` and the `GcTriggerPolicy::after_gc` stats. Alternatively `clean` takes an elapsed time or clock argument. This is only a suggestion. |
| B5 | `compose_format::format` calls `Source::from_string` twice per call. Each call interns a `FileId::fake` in a global `u16` interner that never frees entries (`compose-syntax/src/file.rs`: `Box::leak`, `.expect("out of file ids")`). | **Latent.** A long-lived worker panics after about 32.7k format calls. | Reuse one interned id per role, or give the formatter a non-interned source. Until then, restart the worker on trap (§6). |
| B6 | `compose-test-support` is a normal `[dependency]` of `compose-resolve` and `compose-types`, and `pub mod fixture` is compiled in unconditionally. | Hygiene | Move it to `[dev-dependencies]` or a feature. It adds size and nothing else. |

Measured sizes: the core build (check and format) is 1.37 MB raw, 488 KB gzip and 352 KB brotli.
With the LSP it is 1.44 MB, 511 KB and 369 KB. `wasm-opt -Oz` brings that to 1.19 MB raw, but
the brotli size barely moves (about 355 KB). Release profile: `lto = true`, `codegen-units = 1`.
A check takes 1–3 ms median for small programs and about 30 ms the first time, in Node on this
machine. *Inference:* the browser should be similar, so the worker can re-check on every
keystroke. The bindgen glue size was not measured.

### Compose implications

Milestone 1 is a single-file playground. Only **B1** must be fixed for it. B5 is worth fixing
early. B2 gates multi-file, and B4 gates Run.

## 3. Prior art

| Playground | Engine | Editor | Wasm size (checked 2026-11-23) | Notes |
|---|---|---|---|---|
| Ruff ([play.ruff.rs](https://play.ruff.rs), [README](https://raw.githubusercontent.com/astral-sh/ruff/main/playground/README.md)) | `ruff_wasm`, wasm-bindgen | Monaco 0.57.0, React | 10.1 MB raw, 3.5 MB br | Share links stored in a Cloudflare KV-backed API, giving URLs like `/<uuid>`. Separate publish workflow ([publish-playground.yml](https://raw.githubusercontent.com/astral-sh/ruff/main/.github/workflows/publish-playground.yml)). |
| ty ([play.ty.dev](https://play.ty.dev)) | `ty_wasm` | Monaco 0.57.0, plus Pyodide to run code | 21.3 MB raw, 8.06 MB br | Multi-file tabs held in memory. Runs code with Pyodide, not with its own compiler. |
| Gleam tour ([tour.gleam.run](https://tour.gleam.run/), [repo](https://api.github.com/repos/gleam-lang/language-tour)) | Gleam compiler in wasm, compiling to JS that the page runs | Small custom editor | 4.87 MB raw, 1.68 MB gz | Tour lessons are a static site with the compiler embedded. |
| Oxc ([playground.oxc.rs](https://playground.oxc.rs)), Biome ([biomejs.dev/playground](https://biomejs.dev/playground/)) | wasm-bindgen | Monaco or CodeMirror | not measured | Worker-hosted analysis. |
| Go ([golang/playground](https://raw.githubusercontent.com/golang/playground/master/README.md)) | Server-side sandbox ([sandbox.go](https://raw.githubusercontent.com/golang/playground/master/sandbox/sandbox.go)) | textarea | n/a | Shows the cost of server execution. |
| Rust ([rust-playground](https://raw.githubusercontent.com/rust-lang/rust-playground/main/README.md)) | Server-side containers | Ace or Monaco | n/a | Same. |

**Compose implications:** Compose's wasm is 7–25× smaller than Ruff's or ty's, so loading is not
a concern. Everyone in the table except Go and Rust runs analysis client-side. Compose can stay
fully static until share links need storage.

## 4. Options per decision

### 4.1 Rust → wasm toolchain

- The rustwasm GitHub org was sunset, and `wasm-bindgen` moved to its own org
  ([Inside Rust, 2025-07-21](https://blog.rust-lang.org/inside-rust/2025/07/21/sunsetting-the-rustwasm-github-org/)).
  `wasm-pack` is maintained there. v0.15.1 shipped on 2026-10-30
  ([releases](https://api.github.com/repos/wasm-bindgen/wasm-pack/releases?per_page=3)).
- The CLI's `--target web` emits an ES module. TypeScript `.d.ts` output is on by default
  ([CLI reference](https://wasm-bindgen.github.io/wasm-bindgen/reference/cli.html)).
  *Inference, widely documented but not on that page:* the CLI version must match the crate
  version exactly, so pin both.
- WASI p2 with jco and the preview2 shim also runs in browsers
  ([jco](https://raw.githubusercontent.com/bytecodealliance/jco/main/README.md),
  [preview2-shim](https://raw.githubusercontent.com/bytecodealliance/jco/main/packages/preview2-shim/README.md)).
  It adds a JS shim layer and gives nothing that D1 and D2 do not already give through `World`.
- Boundary encoding: `serde-wasm-bindgen` converts directly to JS values
  ([README](https://raw.githubusercontent.com/RReverser/serde-wasm-bindgen/main/README.md)).
  LSP messages are already JSON, so JSON strings are the simplest choice. Type generation:
  `ts-rs` ([README](https://raw.githubusercontent.com/Aleph-Alpha/ts-rs/main/README.md)) or
  `tsify` ([README](https://raw.githubusercontent.com/madonoharu/tsify/main/README.md)).

**Recommendation:** `wasm32-unknown-unknown`, `wasm-bindgen` and the CLI pinned in CI.
`wasm-pack` is optional. Strings cross the boundary.

### 4.2 Boundary: bespoke API or LSP over `postMessage`

| | Bespoke `#[wasm_bindgen]` API (`check(text) -> diagnostics`) | LSP session in a worker |
|---|---|---|
| Reuse | Re-implements hover, completion and rename glue in JS | Reuses every `compose-lsp` feature, plus future ones (incremental M10) |
| Editor integration | Custom | `@codemirror/lsp-client` and Monaco LSP clients speak LSP directly |
| Cost | Small | Needs refactor B1 (the transport-free session) |
| Extras | Easy | Custom `compose/*` requests: explain error code, rendered diagnostics, version, later run |

**Recommendation:** run the LSP in a module Web Worker. The transport is `postMessage` of JSON
strings. Add a few custom `compose/*` methods.

### 4.3 Editor

- `@codemirror/lsp-client` is CodeMirror's official LSP client. It has a pluggable `Transport`
  interface (send plus subscribe) and a `Workspace` abstraction
  ([README](https://raw.githubusercontent.com/codemirror/lsp-client/main/README.md),
  [typings](https://unpkg.com/@codemirror/lsp-client/dist/index.d.ts)). The typings were read
  because the [reference page](https://codemirror.net/docs/ref/#lsp-client) was truncated when
  fetched. Its features are diagnostics, completion, hover, signature help, formatting, rename
  and go-to-definition. Code actions and prepareRename need small extensions (verified by reading
  `dist/index.js`).
- Monaco does not support mobile browsers
  ([README](https://raw.githubusercontent.com/microsoft/monaco-editor/main/README.md)). Its native
  LSP client `@vscode/monaco-lsp-client` is early
  ([README](https://raw.githubusercontent.com/microsoft/monaco-editor/main/monaco-lsp-client/README.md),
  [npm](https://registry.npmjs.org/@vscode/monaco-lsp-client)). `monaco-languageclient` pulls in
  the VS Code API layer
  ([README](https://raw.githubusercontent.com/TypeFox/monaco-languageclient/main/README.md)).
- Measured with esbuild (minified, gzip): CodeMirror with lsp-client is about 146 KiB. Monaco's
  editor API alone is at least 718 KiB.
- Accessibility: CodeMirror does not trap Tab by default, and its keyboard-focus guidance covers
  Escape then Tab ([tab example](https://codemirror.net/examples/tab/)).

**Recommendation:** CodeMirror 6 with `@codemirror/lsp-client`.

### 4.4 Syntax highlighting: one source of truth

The options:

- (a) Compiler-owned token classification exported from wasm, through LSP semantic tokens or a
  `compose/tokens` request. This follows ADR 0024's authority argument.
- (b) Run `tree-sitter-compose` with `web-tree-sitter`
  ([binding_web README](https://raw.githubusercontent.com/tree-sitter/tree-sitter/master/lib/binding_web/README.md)).
  It adds a runtime plus a grammar wasm that was not built here, because the local CLI is 0.20.8.
- (c) A TextMate grammar with Shiki
  ([load-lang](https://shiki.style/guide/load-lang),
  [theme colors](https://shiki.style/guide/theme-colors)). That is a third grammar to keep in sync.
- (d) A Lezer or `StreamLanguage` mode with `@lezer/highlight` `classHighlighter`
  ([typings](https://unpkg.com/@lezer/highlight/dist/index.d.ts)).

**Recommendation:** spike (a). Define one shared `tok-*` class taxonomy that mirrors the Zed
`highlights.scm` capture names, and a CSS-variable theme. The playground (via semantic tokens),
static site code blocks (the same wasm run at build time, or Expressive Code with a custom
highlighter, whose integration is **unverified**:
[Expressive Code](https://expressive-code.com/key-features/syntax-highlighting/)) and Zed all
colour the same token classes. Fall back to a `StreamLanguage` lexer for the first paint. Keep
tree-sitter for Zed.

### 4.5 Site stack and hosting

- Astro's `public/` directory is copied through unchanged, and `client:only` islands render only
  in the browser ([project structure](https://docs.astro.build/en/basics/project-structure/),
  [directives](https://docs.astro.build/en/reference/directives-reference/)). Starlight adds docs
  navigation and CSS custom-property theming
  ([CSS guide](https://starlight.astro.build/guides/css-and-tailwind/),
  [code blocks](https://starlight.astro.build/guides/authoring-content/#code-blocks)).
- GitHub Pages can deploy from a custom workflow using `upload-pages-artifact` and
  `deploy-pages`, with `pages: write` and `id-token: write` permissions
  ([custom workflows](https://docs.github.com/en/pages/getting-started-with-github-pages/using-custom-workflows-with-github-pages),
  [limits](https://docs.github.com/en/pages/getting-started-with-github-pages/github-pages-limits)).
  Custom response headers are not documented. That inference rests on the docs' silence and on
  secondary community threads. Cloudflare
  ([`_headers`](https://developers.cloudflare.com/pages/configuration/headers/),
  [Workers static assets](https://developers.cloudflare.com/workers/static-assets/migration-guides/migrate-from-pages/))
  and Netlify ([headers](https://docs.netlify.com/manage/routing/headers/)) support custom
  headers.
- COOP and COEP are needed only for `SharedArrayBuffer`, which means wasm threads
  ([MDN](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/SharedArrayBuffer)).
  Compose does not need threads, so GitHub Pages is enough.
- Share links: compress with `CompressionStream("deflate-raw")`
  ([MDN](https://developer.mozilla.org/en-US/docs/Web/API/CompressionStream)) and base64url-encode
  into the fragment. The fragment is never sent to the server
  ([RFC 9110 §4.1](https://www.rfc-editor.org/rfc/rfc9110.html#section-4.1)). Brotli in
  `CompressionStream` was not verified. A KV-backed short-link service, as Ruff uses, can come
  later.

**Recommendation:** an Astro site, with Starlight once docs exist. Host on GitHub Pages for M1
and fold rustdoc into the same Pages artifact: either keep the `/compose/compose/` URLs or move
them under `/api/`. Move to Cloudflare Workers static assets if custom headers or storage become
necessary.

## 5. Decisions

| # | Decision | Status |
|---|---|---|
| D1 | **Current time comes from the `World` trait.** `World` gains a clock method that each host implements: `SystemWorld` with `std::time`, the playground with `performance.now()`/`Date.now()` through JS, and `EditorWorld`, `ExampleWorld` and the test worlds with a fixed or `std` clock. Values are `Duration`s (monotonic since a host origin; wall time since `UNIX_EPOCH`), because wasm cannot build an `Instant`. The GC receives measured durations from the runtime (B4). Tracing stays off in wasm (B3). | **Decided** (user) |
| D2 | **Program file I/O goes through `World`** once the language library gains file support. The playground serves files from memory. Host-side `std::fs` (`SourceStore` disk reads, `discovery.rs`, `compose-format/src/config.rs`) belongs to the CLI and LSP hosts. The wasm build avoids it through the `untitled:` single-file path (M1) and an in-memory `compose-project` backend (M2). | **Decided** (user) |
| R1 | `wasm32-unknown-unknown` with pinned `wasm-bindgen`. New `compose-wasm` cdylib crate. | Recommended |
| R2 | Transport-free `compose-lsp::Session` running in a module Worker. JSON over `postMessage`. Custom `compose/*` methods. | Recommended |
| R3 | CodeMirror 6 with `@codemirror/lsp-client`, plus small extensions for code actions and prepareRename. | Recommended |
| R4 | Highlighting comes from compiler token classification and a shared `tok-*` taxonomy (spike first). | Recommended |
| R5 | Astro site in `web/`. Playground as an island. Framework-light TypeScript UI. | Recommended |
| R6 | GitHub Pages, one artifact together with rustdoc. Fragment-encoded `#v1:` share links. | Recommended |
| R7 | Hand-written CSS custom-property tokens. DTCG and Style Dictionary deferred. | Recommended |
| R8 | CI job: wasm build, brotli size budget, Playwright and axe e2e, TS type diff check. Fix the `rust.yml` `master` → `main` trigger. | Recommended |
| O1–O6 | See §10. | Open |

## 6. Recommended architecture

```
 page (Astro, static)                       module Web Worker
 ┌──────────────────────────────┐ postMessage ┌───────────────────────────────┐
 │ playground UI (TS)           │  JSON-RPC   │ worker.ts                     │
 │  - CodeMirror 6 editor       │◄──────────► │  - latest-wins coalescing     │
 │  - @codemirror/lsp-client    │   strings   │  - restart on trap            │
 │    (Transport = Worker port) │             │        │ wasm-bindgen          │
 │  - diagnostics / explain     │             │  compose-wasm (cdylib)        │
 │    panel, share, examples    │             │  - Session::handle(msg)->outbox│
 └──────────────────────────────┘             │  - PlaygroundWorld (D1 clock  │
                                              │    via JS, D2 memory files)   │
                                              └────────┬──────────────────────┘
                                                       │ Rust calls
            compose-lsp::Session ── compose-types / compose-resolve / compose-syntax
                     │                compose-format::format   compose-library (World)
                     └── compose-project (in-memory backend, M2)
```

- The worker owns all compiler state. The page never touches wasm memory.
- Messages are string JSON-RPC. `didChange` bursts are coalesced so that only the latest
  version is checked.
- When the worker traps, the page restarts it and replays the open documents. This also covers
  B5.
- Run (later): the MIR `Execution` uses budgets and yields. The worker can be killed with
  `Worker.terminate()` as a hard stop
  ([MDN](https://developer.mozilla.org/en-US/docs/Web/API/Worker/terminate)). Output goes through
  `World::write`, which posts messages to the page.

## 7. Milestone 1: the playground

**In scope:**

- A `compose-wasm` crate with the transport-free session (B1).
- A single `untitled:` document.
- Live diagnostics, hover, completion, go-to-definition within the file, rename, format, and quick
  fixes.
- A `compose/explain` request that renders error-code explanations.
- Highlighting: start with the `StreamLanguage` lexer and switch to semantic tokens if the spike
  lands.
- An examples dropdown built from `examples/`, `#v1:` share links, a light/dark theme, and a
  version string.
- An Astro shell page deployed to GitHub Pages.

**Out of scope:** running programs; multi-file projects; an account system or short links; the
docs site; the tutorial.

**Acceptance criteria:**

1. Cold load to the first diagnostic in under 2 s on a mid-range laptop. The wasm stays at or
   under 450 KB brotli, enforced in CI.
2. Diagnostics update within one animation frame plus the check time after a keystroke, without
   blocking input.
3. Every LSP capability listed above works through `@codemirror/lsp-client`, covered by
   Playwright tests.
4. A share link round-trips the source exactly. The link format is versioned.
5. No `Instant::now`, `SystemTime::now` or `std::fs` is reachable from the wasm build, verified
   by a Node smoke test that runs a full session.
6. WCAG 2.2 AA (§9). An axe scan is clean. The editor can be left with Escape then Tab.
7. CI builds the wasm and site on PRs, and deploys to Pages from `main`.

**Later milestones:**

- **M2 multi-file:** the in-memory `compose-project` backend (B2, D2), file tabs, and `compose.toml`
  support.
- **M3 Run:** this depends on the MIR interpreter (typed-IR Milestone 4/5). It relies on **both
  `World` decisions**: the clock through `World` (D1, including GC timing, B4) and in-memory file
  I/O through `World` (D2). It also needs output capture through `World::write`, budgets and
  yields, and termination by killing the worker.
- **M4 docs site:** Starlight, with rustdoc folded in, and Compose code blocks highlighted with
  the shared taxonomy.
- **M5 tutorial:** lessons with an embedded playground, in the style of the Gleam tour.

## 8. Repo integration

- Layout: `compose-wasm/` (workspace member, `crate-type = ["cdylib", "rlib"]`) and `web/` (the
  Astro project, with npm lockfile). Build output stays out of git.
- TypeScript types: use `vscode-languageserver-protocol` for standard LSP. Generate types for the
  custom `compose/*` payloads with `ts-rs`, and diff-check them in CI.
- CI: install the target and pinned `wasm-bindgen-cli`, build the release wasm, then gate on its
  brotli size. Run Node session smoke tests, `npm ci && astro build`, and Playwright with axe.
  Deploy with `deploy-pages`. Replace the old `gh-pages` branch flow so rustdoc and the site
  share one artifact.

## 9. Design system starting point

- **Source:** reuse the token vocabulary and visual language of
  `sites/compose-inference-explainer/dist/styles.css` (an untracked, separate repo).
- **Token layers:** primitives (palette, type scale, spacing, radius) map to semantic tokens
  (`surface`, `text`, `muted`, `border`, `accent`, `focus`, `diagnostic-error/warning/info`,
  `tok-*`). Component tokens are added only where needed.
- **Theming:** light and dark use `light-dark()` on `color-scheme`
  ([MDN](https://developer.mozilla.org/en-US/docs/Web/CSS/color_value/light-dark)).
- **Format:** hand-written CSS custom properties. DTCG reached its 2025.10 report
  ([format](https://www.designtokens.org/TR/2025.10/format/)), and Style Dictionary supports it
  ([DTCG support](https://styledictionary.com/info/dtcg/)). Both are optional later, if tokens
  need exporting to other tools. They are not warranted at this scale.
- **Proposed contrast fixes (inference, contrast computed locally):**
  - muted text: `#5a6660` (light)
  - strong line: `#8b8576` (light) / `#6f7a73` (dark), for 3:1 non-text contrast
  - error: `#a3262b` / `#ff8f87`, soft backgrounds `#f7dedb` / `#4a1f1d`
  - warning: `#7d5600` / `#e8c069`, soft backgrounds `#f4e6c4` / `#3d2f10`
  - fix the 9–10 px fonts and muted-on-soft text pairs
- **WCAG 2.2 baseline** ([WCAG 2.2](https://www.w3.org/TR/WCAG22/)):
  - 1.4.3 text contrast
  - 1.4.11 non-text contrast
  - 1.4.10 reflow
  - 2.1.2 no keyboard trap (Escape then Tab out of the editor)
  - 2.4.7 and 2.4.11 visible, unobscured focus
  - 2.5.8 target size of at least 24×24 px
    ([understanding](https://www.w3.org/WAI/WCAG22/Understanding/target-size-minimum.html))
- **Components for M1:** button, icon button, select, tabs, toolbar, split pane, diagnostics
  list, popover (hover and completion styling through CodeMirror's theme,
  [styling](https://codemirror.net/examples/styling/)), toast, and code token classes.

## 10. Open questions

1. **O1 Clock shape:** one `World::now()` returning a monotonic `Duration`, or separate monotonic
   and wall methods? Which time does the language library expose to programs?
2. **O2 GC timing:** does the runtime measure around `clean`, does `clean` take an elapsed or
   clock parameter, or is `gc_duration` dropped?
3. **O3 Semantic tokens:** should `compose-lsp` implement `textDocument/semanticTokens` (it
   benefits Zed and VS Code too), or should a playground-only `compose/tokens` request be added?
4. **O4 Domain and URLs:** stay on `<user>.github.io/compose`? Can rustdoc URLs move to `/api/`?
5. **O5 Share-link persistence:** is a fragment-only link acceptable long-term, or is a KV short
   link wanted (which needs a non-Pages host)?
6. **O6 Explainer site:** should `sites/compose-inference-explainer` become part of the website
   or stay separate?

## Unverified or not measured

- The grammar wasm size for `tree-sitter-compose`.
- The `wasm-bindgen` JS glue size.
- Expressive Code's custom-highlighter integration.
- Brotli support in `CompressionStream`.
- Biome and Oxc wasm sizes.
- The absence of custom headers on GitHub Pages, which is inferred from the docs and from
  secondary sources.
- The exact current `wasm-bindgen` version, which should be pinned when the crate is added.
