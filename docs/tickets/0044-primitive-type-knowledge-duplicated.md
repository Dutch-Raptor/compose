# T-0044: Primitive and core-type knowledge is keyed on spelling and duplicated across layers

Status: open

Severity: medium-high. Standards: layers and contracts (change amplification; information hiding;
domain vocabulary); misuse resistance.

- Rust-identifier-to-core-type mappings in `compose-macros`: `compose-macros/src/ty.rs:183-189`,
  `compose-macros/src/func.rs:308-334` (the last path segment `String`/`Str`/`EcoString`, `Vec`,
  `Display`/`ComposeDisplay`, and `usize` mapped to `Int`), `compose-macros/src/scope.rs:361-363`
  (`is_primitive`, including an unsupported `f64`).
- Compose name lists: `compose-library/src/namespace.rs:98, 172-174`, `compose-library/src/lib.rs:70-83`
  (Unit's native name is `"()"`), `compose-types/src/check/library.rs:103-111`, and
  `compose-resolve/src/resolver.rs:1109-1117` (`primitive_type_alias`, which additionally accepts
  `i32`, `i64`, `Str`, and `str`, none of which CONTEXT.md mentions).

The lists already disagree (`"unit"` is declared a type but bound nowhere; the alias target
`"()"` is never a bound global), adding a primitive means editing at least six places in four
crates, and because the macros match the last path segment, a host's own `mylib::Vec` or
`mylib::Display` is silently published as the core type in its checked signature. The
foundation-layer macro crate also hard-codes `compose-library` type names.

Fix sketch: `compose-library` publishes one table of core types and aliases (through `type_info`
or `ResolutionEnvironment`) that resolution and checking consume; delete the resolver's alias
table, or document intended spellings in CONTEXT.md; resolve core types in macros through a
trait on the Rust type (`NativeType::type_expression`) rather than identifier text.
