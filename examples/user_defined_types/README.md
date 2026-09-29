# User-defined type examples

These examples demonstrate Compose's initial reference-type class support:

- `01_fields_and_aliasing.cmps` shows direct construction, field access, mutation
  through an immutable binding, and shared reference identity.
- `02_generic_classes.cmps` shows generic class declarations and construction
  inference from fields and annotations.
- `03_inherent_methods.cmps` shows separate `impl` blocks, associated functions,
  `Self`, receiver methods, method chaining, and qualified receiver methods.

Run an example from the repository root with:

```console
cargo run -p compose-cli -- file examples/user_defined_types/03_inherent_methods.cmps
```

Or statically check it without executing it:

```console
cargo run -p compose-cli -- check examples/user_defined_types/03_inherent_methods.cmps
```
