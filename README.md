# The Compose Programming Language

```rust
fn main() {
    println("'Hello, world' from Compose!");
}
```

Compose is a functionally flavoured interpreted programming language with Rust-like syntax.

Features:
- Expression focused: blocks and control flow (`if`, `match`, loops) are expressions and produce values.
- Functions as first-class citizens
- High quality diagnostics
- Variables are immutable by default
- Garbage collection
- Portable: runs on any platform that supports rust

<div class="warning">

Compose is being developed as a hobby project and is not intended for production use.

</div>

For more thorough documentation about the language, embedding the language in your application, or using the CLI check out the [docs](https://dutch-raptor.github.io/compose/compose/).

# CLI Quick start

## Zed editor support

See [Compose for Zed](editors/zed/README.md) for syntax highlighting, live
diagnostics, quick fixes, hover types, definitions, and references in `.cmps` files.
The [Compose language server](compose-lsp/README.md) also works with other LSP clients.
Whole-document formatting uses the same engine as `compose fmt`; see the
[formatter guide](compose-format/README.md) for CLI usage and configuration.

If you want to try out Compose, the easiest way is to use the CLI.

The `compose` CLI lets you run Compose programs, explore them interactively, and inspect errors.


## Installation

Install the latest version from GitHub using [Cargo](https://doc.rust-lang.org/cargo/):

```bash
cargo install --git https://github.com/Dutch-Raptor/compose.git
```

After installation, the `compose` executable will be available on your PATH:

```bash
compose --version
```

## Usage

Create a new file called `hello.cmps` with the following contents:

```rust
fn main() {
    println("Hello, from Compose!");
}
```

and run it:

```bash
compose file hello.cmps
```

This should print `Hello, from Compose!` to the console.

Normal `file`, `check`, and `infer` commands check the complete declared module
tree before startup. Module top levels contain items only; execution begins in a
root-level `fn main()` with no parameters and result `()` (which may be omitted)
or `!`. REPL and embedding evaluation remain separate expression/statement APIs.

Declare modules with `mod name;` or `mod name { ... }`, and import declarations
with `use name::item;`. A minimal `compose.toml` marks a package boundary; direct
files without one use their parent directory as the boundary. See the runnable
[module example](examples/modules/README.md).

Generic interfaces, `concrete fn`, `From`/`Into`, and cross-type equality are
described in the [interface guide](docs/interfaces.md). Run the complete example
with `compose file examples/general_interfaces.cmps`.

### Run a file

```bash
compose file hello.cmps
```

### Start a REPL

```bash
compose repl
```

Load a file in the REPL:

```bash
compose repl --from prelude.cmps
```

### Explain an error

```bash
compose explain E0003
```

This gives examples, explanations, and suggested fixes.

## Development

Source comments, API documentation, and workflow terminology follow the
[source comments and workflow terminology guide](docs/source-comments-and-workflow-terminology.md).
