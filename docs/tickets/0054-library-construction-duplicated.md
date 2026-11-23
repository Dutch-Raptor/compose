# T-0054: `Library` construction duplicates the standard declaration builders

Status: open

Severity: medium. Standards: proportionality (duplication).

`Library::empty` (`compose-library/src/lib.rs:140-171`) re-implements `add_partial_equality` and
`add_display` (`compose-library/src/foundations/type_info.rs:48-60, 78-97`) almost line for line.
The Display owner is inserted twice (`lib.rs:98-101`, `178-181`), `install_equality` runs from
both constructors, `std` is defined twice (`lib.rs:85`, `104-105`) so the second module's scope
contains the first, stale `std`, and the global module is named `"global"` in `default` but
`"std"` in `empty` (`lib.rs:95` versus `175`), so `ResolutionEnvironment::name` depends on the
constructor. Separately, the `FuncType`-to-`Receiver` mapping is written twice
(`compose-library/src/foundations/types/ty.rs:230-234`, `compose-library/src/interfaces.rs:353-359`).

Fix sketch: build `empty` from shared core helpers, have `default` extend it, define `std` once,
and add one `impl From<FuncType> for Receiver`.
