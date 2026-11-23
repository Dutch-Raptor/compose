# Compose website

The static site and the browser playground, built with Astro. The playground
runs the Compose language server as WebAssembly in a Web Worker and edits code
with CodeMirror 6.

## Requirements

- Rust with the `wasm32-unknown-unknown` target
- `wasm-bindgen-cli` at the version pinned in `compose-wasm/Cargo.toml`
- Node 24 and pnpm 10

## Commands

Run these from `web/`:

| Command             | What it does                                                       |
| ------------------- | ------------------------------------------------------------------ |
| `pnpm wasm`         | Builds `compose-wasm` into `src/wasm` and enforces the size budget |
| `pnpm explanations` | Renders the diagnostic-code explanations into `src/generated`      |
| `pnpm dev`          | Serves the site with live reload                                   |
| `pnpm build`        | Type-checks and builds the static site into `dist`                 |
| `pnpm preview`      | Serves `dist` locally                                              |
| `pnpm test`         | Runs the Playwright and accessibility tests against the built site |

Run `pnpm wasm` and `pnpm explanations` before the first build. Run `pnpm wasm`
again after changing any Rust code the language server uses, and
`pnpm explanations` after changing an explanation or the diagnostics it shows.

In production, `compose-site-server` serves `dist` and the rustdoc output; see
the repository's `Dockerfile` and `fly.toml`.

## Layout

- `src/playground/`: the editor, the worker, the language-server extensions
  for semantic tokens, quick fixes, and checked renames, and the terminal pane
  that shows the compiler's own report and the explanations of its codes.
- `src/styles/tokens.css`: design tokens for the Workbench direction.
- `tests/`: browser tests, including axe checks of both color schemes.
