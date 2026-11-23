# Compose for Zed (local development extension)

This extension recognizes `.cmps` files and starts the language server with `compose lsp`. It provides
diagnostics, quick fixes, hover types, go to definition, and find references through
the language server. The companion Tree-sitter grammar adds syntax highlighting,
bracket matching, and indentation.
Whole-document formatting is provided by the LSP using the shared
[formatter](../../compose-format/README.md). Use Zed's Format Document action;
format-on-save can use the same document-formatting capability.

For package files, diagnostics and navigation use the linked module tree rooted
at the package's `main.cmps` or a conventional example entry point. Opening the
package directory itself (with `compose.toml` at the workspace root) is supported.
Unsaved module buffers participate in checking, and changing or closing one
refreshes diagnostics in other open files. Untitled documents retain single-file
analysis.

## Setup

1. From the Compose repository root, run
   `cargo install --path compose-cli --debug --locked`, then
   `node editors/zed/prepare.mjs`. Installing puts the `compose` CLI in Cargo's executable
   directory so Zed can discover it on PATH. `cargo build` alone does not do this.
   The Node script snapshots the generated grammar
   into a local Git repository and generates `extension.toml` with its local URL.
   This manifest and snapshot are intentionally ignored by Git; repeat preparation
   after moving the checkout or updating the grammar.
2. If Cargo's executable directory is on Zed's PATH, no binary setting is needed.
   Otherwise, or if you prefer `cargo build -p compose-cli` instead of installing,
   merge the following into Zed's settings, replacing the path with the absolute
   path to your built executable:

   ```json
   {
     "lsp": {
       "compose-lsp": {
         "binary": {
           "path": "C:/path/to/compose/target/debug/compose.exe"
         }
       }
     }
   }
   ```

   On macOS/Linux, use `/path/to/compose/target/debug/compose`. Zed passes the
   `lsp` argument unless you set `binary.arguments` yourself.
3. In Zed's Extensions view, select **Install Dev Extension** and choose this
   `editors/zed` directory. Rust must be installed through rustup. Current Zed
   builds the extension for `wasm32-wasip2`; if necessary run
   `rustup target add wasm32-wasip2` first.
4. Open [example.cmps](example.cmps). Zed should identify the language as Compose
   and start the server. Hover over `answer` to see `Int`. Use **Go To Definition** and
   **Find All References** actions on `identity` or `value`.
5. Delete the semicolon between the two `let` statements in `main`.
   The diagnostic should appear immediately; open code actions at that error
   and apply the suggested semicolon fix. Replace `identity(1)` with
   `identity(true)` to see the `Int` annotation produce a type error.

After code changes, repeat the install command (or rebuild when using an explicit
binary path), then use **Restart Language Server** in Zed. On Windows, stop the
running server first if replacing its executable reports that the file is in use.
The `binary.arguments` and `binary.env` settings are also passed through by
the launcher; this server currently needs no arguments.

## Checking programs

Install the CLI with `cargo install --path compose-cli --debug --locked` from the
Compose checkout, and ensure `compose` is on Zed's terminal PATH. After reinstalling
the dev extension, file-level, non-generic `fn main()` definitions get a gutter
play button. Clicking it saves all edited buffers and runs `compose check` with the
entry file's absolute path in Zed's built-in terminal. The working directory is
the entry file's directory; diagnostics remain visible after checking. Execution
will return when the typed-IR runtime is available.
Inline-module functions, methods, nested functions, prototypes, and parameterized
or generic `main` functions do not get this button.

For a custom CLI binary, override the `Compose: check $ZED_FILENAME` task in your
project's `.zed/tasks.json`, retaining its `compose-check` tag and using an absolute
executable path for `command`. This task is independent of the LSP binary setting.

## Extension development

The extension is a standalone Cargo workspace so its WASM build stays separate
from the native compiler:

```sh
cargo build --manifest-path editors/zed/Cargo.toml --target wasm32-wasip2 --release --locked
```

Zed handles the final development-extension installation. If it cannot find the
server, check the absolute binary path or restart Zed after changing PATH. If the
file language is not Compose, select it manually from the language selector.
If highlighting works but no LSP features appear, check Zed's log for
`Compose LSP was not found`: the grammar can load even when the executable is
missing. Install the server as in step 1, then run **Restart Language Server**
with a Compose file active. Reinstalling the extension alone will not install
the language-server executable.

The editor grammar lives in `tree-sitter-compose`; the compiler's Rust parser remains
authoritative for diagnostics. It gives declarations and functions enough structure for
Zed text-object navigation, while keeping expressions as tolerant token groups so useful
editor structure survives incomplete code. After grammar edits, run `tree-sitter generate
--no-bindings` from that directory, then run `node tree-sitter-compose/test/verify.mjs`
and `node editors/zed/prepare.mjs` from the repository root.

Structured syntax includes modules and nested/aliased `use` trees, function and
generic interface signatures and declaration bounds, `concrete fn` members,
defaults and variadics, qualified types, per-bound `concrete` in `where` clauses,
`Fn` callable types, unit `()`, and never `!`. Unfinished imports tolerate missing
closing braces and semicolons so following declarations remain navigable; the
compiler still reports those syntax errors. The verification script covers corpus
trees, editor queries, highlighting captures, and every checked-in example.

The generated `src/parser.c`, `src/grammar.json`, and `src/node-types.json` are
intentionally checked in. Zed fetches a pinned grammar revision and compiles its C parser;
it does not evaluate `grammar.js` as part of installing this extension. Keeping these files
in the grammar revision also lets consumers build without the Tree-sitter CLI or Node.js.

On Windows setups where Node cannot resolve a junction, add
`--preserve-symlinks --preserve-symlinks-main` to the Node commands. Building the
grammar inside Zed may require its supported C-to-WASM toolchain (wasi-sdk).
For future publication, replace the grammar placeholders in `extension.toml.in`
with a public Git repository and pinned revision, and set `path = "tree-sitter-compose"`
when referencing this repository. Automatic language-server downloads are not
implemented; the extension launches the local executable.

See Zed's [development extension instructions](https://zed.dev/docs/extensions/developing-extensions)
and [language extension API](https://docs.rs/zed_extension_api/0.7.0/zed_extension_api/trait.Extension.html).
