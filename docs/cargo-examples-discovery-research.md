# Cargo examples and Compose entry discovery

Research date: 2026-09-30. This note informs the completion plan; Compose proposals below are not settled language rules.

## Primary-source facts

Cargo's package manifest is `Cargo.toml`; it supplies compilation metadata. Cargo locates it by searching the working directory and its ancestors, or accepts an explicit manifest path. This boundary is not inferred from finding a `main` function. [Manifest format](https://doc.rust-lang.org/cargo/reference/manifest.html), [cargo locate-project](https://doc.rust-lang.org/cargo/commands/cargo-locate-project.html)

Cargo targets are configured in the manifest or inferred from conventional layouts. Examples are normally executable targets with `main`; they can consume the package library's public API and dependencies, including development dependencies. `cargo run --example name` selects an example. Cargo normally compiles examples during tests without running their test functions. Target paths can be explicitly overridden and automatic example discovery disabled. [Cargo targets](https://doc.rust-lang.org/cargo/reference/cargo-targets.html)

The conventional roots are `src/main.rs` for the default executable and `src/lib.rs` for the library. An example can be `examples/foo.rs`, or `examples/foo/main.rs` with sibling module files; in the latter case the directory supplies its target name. Example roots need not all be named `main.rs`. [Package layout](https://doc.rust-lang.org/cargo/guide/project-layout.html)

Rust compiles from a selected source root, loading additional files through module declarations. A file's position in the module tree is determined from outside that file. Thus each example has its own module root, rather than becoming a child module of the package's executable. [Crates and source files](https://doc.rust-lang.org/reference/crates-and-source-files.html)

Rust external modules use `foo.rs` or `foo/mod.rs`, but not both. Nested module paths determine directories. Path attributes permit other source locations. [Modules](https://doc.rust-lang.org/reference/items/modules.html#module-source-filenames)

The current Cargo documentation lists direct single-file execution under the nightly `-Zscript` feature. It still uses ordinary Rust with `fn main() {}`; an embedded manifest is optional, and single-file package roots are explicitly selected rather than automatically discovered. This is not a top-level-statement scripting syntax. [Cargo script feature](https://doc.rust-lang.org/cargo/reference/unstable.html#script)

## Inferences and Compose options

The useful Cargo idea is **several independently runnable roots**, not “every runnable file must be called main.” Compose could conventionally recognize `main.cmps`, `examples/foo.cmps`, and `examples/foo/main.cmps`, all with ordinary `fn main() {}`. A quick example gains one small wrapper but no special scripting semantics. CLI example selection can mirror Cargo without committing to a package name or manifest format yet.

Cargo's manifest provides the project boundary and target inventory. Removing it leaves an explicit design obligation: choose a source-level root marker, a tightly specified directory convention, or a small project marker. A `main` function alone identifies a possible executable, not which executable owns an arbitrary opened child module. Upward search for the nearest `main.cmps` also does not identify a sibling single-file example root.

Logical consequence of Rust's external module rules: `main.rs` and `lib.rs` can both declare `mod shared;` and load the same `shared.rs` in distinct compilation contexts. Compose should likewise not assume a physical source file has exactly one module identity. Completion's semantic keys should include the selected root and logical module path, not just the URI. If several roots contain an opened file, tooling needs a deterministic context policy or an explicit ambiguity report; neither filename nor `fn main` universally resolves this.

Sharing a library between examples is a separate dependency/root-relationship feature. Cargo examples do not achieve it by searching upward and merging their root namespace with the application's namespace. For a first manifest-free Compose milestone, examples can have their own declared module trees; a shared `lib.cmps` and a namespace for referring to it require a separate decision rather than an accidental `root::` reinterpretation.

Recommended interview decisions: settle the discovery boundary; settle whether standalone roots may use arbitrary filenames; settle ambiguous ownership; and decide whether shared-library roots are included now or deferred. Keep module resolution and editor root discovery in one compiler-owned service so CLI execution and auto-import edits agree.
