# T-0046: Workspace lints are off for three crates, and lint suppressions give false reasons

Status: open

Severity: medium. Standards: misuse resistance (a mechanical rung switched off); comments and
documentation (every lint suppression states a true reason).

- `compose-library/Cargo.toml`, `compose-syntax/Cargo.toml`, and `compose-cli/Cargo.toml` lack
  `[lints] workspace = true`, so `unwrap_used`, `unreachable_pub`, `unused_must_use`, and the
  pedantic set do not apply. Accumulated hits include non-test `unwrap()` in
  `compose-syntax/src/ast/atomics.rs:51`, `compose-syntax/src/node.rs:151`,
  `compose-syntax/src/span.rs:255, 282`, `compose-syntax/src/parser/pattern.rs:94`, and
  `compose-library/src/foundations/cast/reflect.rs:151`; `pub` items in private parser modules;
  and `SyntaxNode::error_mut` (`node.rs:234`), public with no external user, which lets any crate
  rewrite diagnostics stored in a tree.
- `compose-macros/src/lib.rs:9-11` suppresses `unused` crate-wide because "a helper can be unused
  for one compiled feature set"; the crate has no features. It hides dead code:
  `compose-macros/src/util.rs:106-126, 145-164` (`parse_key_value_array`, `parse_string_array`,
  `Array`), `func.rs:505, 663` (`Param.docs` never read), and the unused `#[external]` stripping
  at `func.rs:59-65`. `util.rs:167-170` (`#[allow(dead_code)]` on `BareType`) gives a similarly
  false reason. `NativeTypeData.title` and `docs` (`compose-library/src/foundations/types/ty.rs:171-175`)
  are never read.
- `compose-types/src/check.rs:197-201` suppresses `dead_code` on `public` with a reason that is
  false: the field is read at `compose-types/src/check/declarations.rs:116`.

Fix sketch: in preparatory commits, enable workspace lints for each crate and fix or narrowly
allow each hit; remove the crate-wide `unused` allow and delete what it hid; prefer
`#[expect(..)]` so stale suppressions fail the build.
