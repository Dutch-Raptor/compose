# T-0082: typeinfo, resolve, and project documentation describes other crates and roadmap, and misses public items

Status: open

Severity: low. Standards: comments and documentation (own the knowledge; roadmap stays out of
documentation comments; document by role).

- `compose-typeinfo/README.md`, included as crate documentation (`lib.rs:1`), says "do not implement
  ... yet" and "remain later work" (lines 19-21, 23-28, 47-49) and documents
  `Library::define_native_type`, `World`, and `#[func]` (lines 23-45), which belong to the library
  and macros crates.
- `EvidenceMode` (`compose-typeinfo/src/semantic.rs:867`) reuses `InterfaceImplementation`'s
  documentation.
- `symbol_origin` (`compose-resolve/src/symbol.rs:261`) is documented as "The expression Id".
- `Target`, `TargetKind`, the `Project` fields, `ModuleNode`, and `ProjectDiagnostic`
  (`compose-project/src/discovery.rs:7-18, 22-25`; `graph.rs:15-26, 66-70`) have no documentation.
- The re-exports at `compose-resolve/src/lib.rs:26` and `compose-project/src/lib.rs:39` are
  undocumented; T-0012 covers the same question for compose-ir.

Fix sketch: trim the README to what typeinfo owns and drop the roadmap; correct the two copied
comments; document the project types and the re-exports.
