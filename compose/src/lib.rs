/*!
# The Compose Programming Language

Compose is a functional-flavoured programming language with Rust-like syntax.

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
- The file system it makes available.
- Standard input and output.
- The standard library.
- A monotonic clock.

Source files could be loaded from disk, stored in memory, or come from any other source.
Standard input and output can be virtualised. The standard library can be customised to provide additional functionality.

In this minimal example, we define a [`World`] that contains a single source file.

```rust
use compose::{
    World,
    library::Library,
    library::diag::{FileError, FileResult},
    syntax::{FileId, NoFiles, Source, Vfs},
};
use std::collections::HashMap;
use std::io::{Read, Write};
use std::time::{Duration, Instant};

struct ExampleWorld {
    main: Source,
    library: Library,
    started: Instant,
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

    // This world has no files beyond its one source.
    fn files(&self) -> &dyn Vfs {
        &NoFiles
    }

    // Time since this world was created.
    fn now(&self) -> Duration {
        self.started.elapsed()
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
            started: Instant::now(),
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

### Checking a complete program

The source is a module containing an entrypoint function. Static checking is the
currently supported embedding surface while the typed-IR runtime is built:

```rust
use compose::types::check_program;
use compose_test_support::{TestWorld, module};

let world = TestWorld::builder()
    .entrypoint("main.cmps", module("fn main() {}"))
    .build()
    .unwrap();
let report = check_program(&world, &world.graph).unwrap();
assert!(report.is_valid());
```

To learn more about embedding Compose in your application, check out the [embedding] documentation.
*/
pub mod cli;
pub mod embedding;
pub mod implementation;
pub mod language;

pub use compose_library::{SourceResult, World, diag::SourceDiagnostic};

#[doc(hidden)]
pub use compose_library as library;
#[doc(hidden)]
pub use compose_project as project;
#[doc(hidden)]
pub use compose_resolve as resolve;
#[doc(hidden)]
pub use compose_syntax as syntax;
#[doc(hidden)]
pub use compose_types as types;
