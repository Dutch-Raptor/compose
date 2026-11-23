# T-0022: Generated documentation tests skip most Compose examples and weaken the rest

Status: open

Severity: high. Standards: misuse resistance (masking: an ignored test in place of verification);
testing (documented behavior needs contract-test evidence); proportionality (two implementations
of one check).

- A fence without `stage(...)` targets `Stage::Run` (`compose-doc/src/block.rs:90`), so
  `pending_execution` is set (`compose-doc/src/realise.rs:454`) and `emit_compose_test`
  (`compose-doc/src/markdown.rs:505-518`) emits it as a `rust,ignore` doctest that rustdoc never
  compiles or runs.
- In `ErrorHandlingMode::EmitAsTests` nothing is verified eagerly either (`markdown.rs:489`), and
  both production consumers use that mode: `compose-doc-macros/src/lib.rs:24-30` (every
  `compose_doc!` chapter of the `compose` book) and `compose-error-codes-doc-tests/build.rs:11-17`
  (every error-code explanation). A plain `compose` example with a type error builds and passes.
- For `stage(check)` fences the generated test (`code_block_as_rust_test`, `markdown.rs:676-756`)
  compares error codes only, while the eager check (`verify_warnings_and_errors`,
  `markdown.rs:614-673`) also rejects a result whose reached stage differs from the target
  (`619-638`), warning that an upstream diagnostic with the same code "proves less".
  `check_fixture` (`compose-types/src/fixture.rs:40-78`) does not enforce the target stage, so
  generated tests accept exactly that case.
- `compose-doc/src/lib.rs:5-8` ("their source is still statically checked") and `lib.rs:25`
  ("Full test coverage") are therefore false.
- The generated source (`markdown.rs:686-745`) names downstream internals as strings:
  `::compose_test_support::{TestWorld, body, module, AnalysisContract, Stage}`,
  `::compose_types::fixture::check_fixture`, `result.errors()`, and `result.frontend.warnings`.
  Renaming any of them compiles cleanly in compose-doc and breaks documentation tests elsewhere,
  and the layering check cannot see these dependencies. `compose/Cargo.toml` takes compose-types
  without the `fixture` feature and relies on Cargo feature unification through compose-doc's own
  dependency.

Fix sketch: have generated doctests call one library-owned checker (for example
`compose_doc::verify_fixture(&fixture, &expectations)` or a `compose-test-support` helper) shared
with the eager path, including the reached-stage check, so generated code targets that one
documented entry point; declare the needed features explicitly in the documentation-tester
crates; make pending-execution fences run their static check instead of being ignored.
