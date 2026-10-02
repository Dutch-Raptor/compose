# Compose language server

`compose-lsp` provides live editor support over LSP on stdin/stdout. It runs the
same static checker as `compose check`; it never executes your program.

From the repository root:

```sh
cargo build -p compose-lsp
cargo test -p compose-lsp
```

The executable is `target/debug/compose-lsp` (`compose-lsp.exe` on Windows).
Alternatively, install it on PATH with `cargo install --path compose-lsp --locked`.
The server takes no arguments. Standard output is reserved for LSP messages.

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
rename, formatting, and semantic highlighting are not implemented.

The adapter keeps one in-memory compiler source per document URI. A URI is an
opaque identity, so unsaved documents work without filesystem reads. The compiler
owns language semantics; this crate owns document lifecycle, protocol messages,
position conversion, and presentation. The Zed launcher is a separate WASM crate
and does not depend on the compiler.

The protocol tests exercise initialization/shutdown, a real stdio subprocess,
diagnostics and fix application, scoped navigation, document isolation, malformed
input recovery, stale versions, and Unicode edits. Capability definitions follow
the [LSP specification](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/).
