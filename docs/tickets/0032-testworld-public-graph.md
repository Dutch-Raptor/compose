# T-0032: `TestWorld` exposes its derived module graph as a public mutable field

Status: open

Severity: low. Standards: invariant ownership (mutation paths through fields); proportionality
(duplicated validation).

`compose-test-support/src/lib.rs:353-358` makes `graph`, `library`, and `policy` public. The graph
is derived from the private `store` and `maps` and rebuilt by `edit` (`lib.rs:858`), and
`entry_point()` (`882`) and `syntax_errors()` (`677-709`) read it. Callers can replace it and
desynchronize it from the source maps; direct uses include `compose/src/lib.rs:160` and the
crate's own tests (`lib.rs:1107-1119`). `edit` also duplicates `fixture_path`'s path validation
(`809-816` versus `440-452`) and the `Project` literal (`805-808` versus `563-566`).

Fix sketch: add `graph()` and `library()` accessors and keep the fields private; have `edit` reuse
`fixture_path` and a stored `Project`.
