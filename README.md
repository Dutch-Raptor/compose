# The Compose Programming Language

```rust
fn main() {
    println("'Hello, world' from Compose!");
}
```

Compose is a functional-flavoured programming language with Rust-like syntax. The
compiler currently provides parsing, name resolution, static checking, formatting,
and language-server support. Execution is temporarily unavailable while the old
syntax evaluator is replaced by a typed-IR runtime.

Features:
- Expression focused: blocks and control flow (`if`, `match`, loops) are expressions and produce values.
- Functions as first-class citizens
- High quality diagnostics
- Variables are immutable by default
- Nominal classes, generics, and coherent interfaces
- Cross-platform Rust implementation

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

The `compose` CLI formats and statically inspects Compose programs. Runtime execution
and the REPL will return after the typed-IR interpreter is available.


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

and check it:

```bash
compose check hello.cmps
```

`check` validates the complete declared module tree. `infer` performs the same
validation and also prints inferred expression types. Module top levels contain
items only, and an executable root declares `fn main()` with no parameters and
result `()` (which may be omitted) or `!`.

Declare modules with `mod name;` or `mod name { ... }`, and import declarations
with `use name::item;`. A minimal `compose.toml` marks a package boundary; direct
files without one use their parent directory as the boundary. See the checked
[module example](examples/modules/README.md).

Generic interfaces, `concrete fn`, `From`/`Into`, and cross-type equality are
described in the [interface guide](docs/interfaces.md). Check the complete example
with `compose check examples/general_interfaces.cmps`.

### Check and inspect a program

```bash
compose check hello.cmps
compose infer hello.cmps
```

### Format source

```bash
compose fmt hello.cmps
```

### Explain an error

```bash
compose explain E0003
```

This gives examples, explanations, and suggested fixes.

## Development

Run the same fail-fast workspace checks used by CI with PowerShell 7:

```powershell
pwsh -NoProfile -File scripts/check.ps1
```

The command checks formatting, strict Clippy, and workspace tests in that order.
When changing repository tooling, also run `pwsh -NoProfile -File scripts/test.ps1`.
CI runs both commands on Linux and Windows.

The [repository commands guide](scripts/README.md) also describes bounded, plain-text
diffs, literal file windows, and ripgrep searches for agent-assisted work.

Source comments, API documentation, and workflow terminology follow the
[source comments and workflow terminology guide](docs/source-comments-and-workflow-terminology.md).
