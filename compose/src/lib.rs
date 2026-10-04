/*!
# The Compose Programming Language

```rust
# compose::test::assert_eval(r#"
println("'Hello, world' from Compose!");
# "#);
```

Compose is a functional-flavoured, interpreted programming language with Rust-like syntax.

Features:
- Expression focused: blocks and control flow (`if`, `match`, loops) are expressions and produce values.
- Functions as first-class citizens
- High quality diagnostics
- Variables are immutable by default
- Garbage collection
- Portable: runs on any platform that supports Rust

<div class="warning">

Compose is being developed as a hobby project and is not intended for production use.

</div>

## Documentation overview

- The [`language`] module documents Compose syntax and semantics.
- The [`implementation`] module documents the internals of the language implementation.
- The [`embedding`] module documents how to embed Compose in your application.
- The [`cli`] module documents the CLI.

## Using this crate

> Below follows a minimal example of embedding Compose in your application. If you want to take a deeper dive, check out the [embedding] documentation.

Add Compose to your dependencies:

```toml
[dependencies]
compose = { git = "https://github.com/Dutch-Raptor/compose.git" }
```

### Creating a [`World`]

Compose is designed to be **embedded** in your application. All interactions with the outside world (like reading files, printing to the console, etc.) go through the [`World`] trait. This allows running Compose in a CLI, in tests, or embedded in another application.

A [`World`] should provide:
- The entrypoint source of the program.
- A way to access source files.
- Standard input and output.
- The standard library.

Source files could be loaded from disk, stored in memory, or come from any other source.
Standard input and output can be virtualised. The standard library can be customised to provide additional functionality.

In this minimal example, we define a [`World`] that contains a single source file.

```rust
use compose::{
    World,
    library::Library,
    library::diag::{FileError, FileResult},
    syntax::{FileId, Source},
};
use std::collections::HashMap;
use std::io::{Read, Write};

struct ExampleWorld {
    main: Source,
    library: Library,
}

impl World for ExampleWorld {
    fn entry_point(&self) -> FileId {
        self.main.id()
    }

    // This example world only supports a single source, so that is the only source it can return.
    fn source(&self, file_id: FileId) -> FileResult<Source> {
        if file_id == self.main.id() {
            Ok(self.main.clone())
        } else {
            Err(FileError::NotFound(file_id.path().as_path().clone()))
        }
    }

    fn library(&self) -> &Library {
        &self.library
    }

    // Write to stdout
    fn write(
        &self,
        f: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        let mut stdout_lock = std::io::stdout().lock();
        f(&mut stdout_lock)
    }

    // read from stdin
    fn read(
        &self,
        f: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        let mut stdin_lock = std::io::stdin().lock();
        f(&mut stdin_lock)
    }
}

impl ExampleWorld {
    fn new(main_source: Source) -> Self {
        Self {
            main: main_source,
            library: Library::default(),
        }
    }
}
```

### Loading source code

Compose source code is represented by the [`Source`](compose_syntax::Source) type.

```rust
use compose::syntax::Source;

let source_text = r#"
    fn main() {
        println("Hello from Compose");
        println(2 + 3);
    }
"#;

let source = Source::from_string("main.cmps", source_text);
```

### Evaluating a complete program

The source is a module containing an entrypoint function. Build the module graph
and evaluate it through the ordinary checked pipeline:

```rust
use compose::evaluation::{eval_program, Machine};
use compose::test::{module, TestWorld};

let world = TestWorld::builder()
    .entrypoint("main.cmps", module("fn main() { println(2 + 3); }"))
    .build().unwrap();
let mut vm = Machine::new(&world);
let result = eval_program(&world.graph, &mut vm);
assert!(result.value.is_ok());
assert_eq!(world.stdout(), "5\n");
```

In application code, construct the graph from your project and source store; this
example uses the shared in-memory fixture to keep the file setup compact.

To learn more about embedding Compose in your application, check out the [embedding] documentation.
*/
pub mod cli;
pub mod embedding;
pub mod implementation;
pub mod language;

pub use compose_eval::{eval_source, eval_source_range, test};
pub use compose_library::{SourceResult, World, diag::SourceDiagnostic, diag::Warned};

#[doc(hidden)]
pub use compose_eval as evaluation;
#[doc(hidden)]
pub use compose_library as library;
#[doc(hidden)]
pub use compose_syntax as syntax;
