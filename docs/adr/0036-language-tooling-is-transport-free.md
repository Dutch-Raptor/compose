# Language tooling is transport-free

The language server must run in a browser worker as well as over stdio, and its
message loop library blocks on threads and reads a clock that wasm cannot provide.
`compose-lsp` is therefore a library whose `Session` takes a protocol message and
returns the messages to send, with no I/O of its own. Each host supplies the
transport: the browser worker passes JSON through `postMessage`, and the `compose`
CLI serves stdio as `compose lsp`.

## Considered options

A separate language-server binary was measured against a subcommand. The two
binaries share almost all of their code, so shipping both cost about 50% more than
one combined binary, and the combined binary is only about 27–31% larger than the
CLI alone. Editor users want both tools anyway, so there is one binary to install.
