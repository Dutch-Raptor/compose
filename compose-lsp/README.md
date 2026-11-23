# Compose language server

`compose-lsp` provides live editor support over LSP. It runs the same static
checker as `compose check`; it never executes your program.

The crate is a library with no transport of its own: a `Session` takes one
protocol message and returns the messages to send. The `compose lsp` command
serves it over stdin/stdout, and other hosts, such as a browser worker, drive the
same session over their own channel.

From the repository root:

```sh
cargo build -p compose-cli
cargo test -p compose-lsp
```

Run the server with `target/debug/compose lsp` (`compose.exe lsp` on Windows), or
install the CLI on PATH with `cargo install --path compose-cli --locked`.
Standard output is reserved for LSP messages.

For an editor setup, see the [local Zed extension](../editors/zed/README.md).

## Initial scope

- Live syntax, name-resolution, and type diagnostics for open `.cmps` files,
  including unsaved edits. Errors, warnings, codes, labels, notes, and hints retain
  the compiler's meaning. Only warnings emitted by the static compiler appear;
  runtime-only warnings do not.
- Quick fixes from the compiler's existing patches. Clients supporting
  `workspaceEdit.documentChanges` receive versioned edits so obsolete fixes can
  be rejected. Other clients receive ordinary workspace edits. Annotation fixes
  use plain placeholder defaults such as `Item`; edit these to the desired type
  after applying the fix. Interactive snippet tab stops are not yet supported.
- Go to definition and find references for resolved single-file symbols,
  including variables, functions, parameters, and generic parameters. References
  respect shadowing and the client's `includeDeclaration` flag. Explicit captures
  retain the resolver's separate identity and point to their capture declaration.
- Prepare rename and rename for source-defined variables, functions, parameters,
  generic parameters, types, modules, fields, methods, and explicit import aliases.
  Edits respect shadowing, include lambda captures, and search only modules
  reachable from the current program root. Unreachable files and other program
  targets are excluded. Shorthand class fields and map entries expand to preserve
  the field/key or bound value as appropriate. Interface method renames coordinate
  the contract, its reachable implementations, and resolved calls; builtin
  contracts cannot be renamed.
  Explicit aliases rename independently of their targets. New names must be valid
  identifiers; keywords, `_`, and reserved receiver/module names are rejected.
  Clients supporting `workspaceEdit.documentChanges` receive current versions for
  open buffers and unversioned edits for closed files; other clients receive
  ordinary workspace edits. External module renames move `name.cmps` or the
  `name/` directory for `name/mod.cmps`. A flat module's external descendants move
  with its lookup directory; inline modules need no file move unless they own
  external descendants. These moves require client support for both document
  changes and the `rename` resource operation, never overwrite existing
  destinations, and follow text edits using the old URIs. Rename notifications
  preserve unsaved buffers after file/directory moves. Rename does not yet check
  for binding-name collisions.
- Hover types for resolved variables and parameters, generic function signatures,
  type names, and integer/boolean literals. Generic binders use their source names;
  unavailable types are displayed as `Unknown`. Hover updates with unsaved edits.
- Receiver-method completion uses interface visibility and evidence: ordinary
  bounds and erased values expose dynamic members; concrete bounds also expose
  concrete members. Hover identifies concrete contracts and shows implementation
  documentation only for a statically selected witness.
- Incremental or full document changes with UTF-16 positions, including Unicode
  and CRLF. Each accepted change publishes diagnostics with its document version;
  closing the document clears them. Analysis is synchronous and recomputes the
  file on every change, appropriate for small files in this first version.

Package imports use linked analysis and unsaved module buffers. Builtins have no
source definition. Malformed syntax can temporarily suppress name resolution
within its enclosing body. Completion currently covers receiver methods;
semantic highlighting is not implemented. Whole-document formatting uses the shared
[Compose formatter](../compose-format/README.md), reads unsaved buffer contents,
and returns UTF-16 text edits without writing files. Syntax errors or invalid
formatter configuration/directives reject the request; type errors do not prevent
formatting. Project width settings apply; indentation is always four spaces.

The adapter keeps one in-memory compiler source per document URI. A URI is an
opaque identity, so unsaved documents work without filesystem reads. The compiler
owns language semantics; this crate owns document lifecycle, protocol messages,
position conversion, and presentation. The Zed launcher is a separate WASM crate
and does not depend on the compiler.

The protocol tests exercise initialization/shutdown, a real stdio subprocess,
diagnostics and fix application, scoped navigation, document isolation, malformed
input recovery, stale versions, Unicode edits, and rename across linked modules
and aliases, fields and methods, interface contracts, and applied file/directory
moves. Capability definitions follow
the [LSP specification](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/).
