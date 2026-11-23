# T-0025: Language server rename accepts `root` and rejects `crate`

Status: open

Severity: medium. Standards: layers and contracts (domain vocabulary: CONTEXT.md lists "Crate"
under _Avoid_ for the root module); misuse resistance (duplicated knowledge kept in sync by hand).

`valid_identifier` (`compose-lsp/src/analysis.rs:544-551`) rejects
`"self" | "Self" | "super" | "crate"`, but the resolver's reserved path heads are
`"root" | "self" | "super"` (`compose-resolve/src/resolver/program.rs:494, 630, 724, 1176`). The
user-facing error is at `compose-lsp/src/lib.rs:497`. Renaming a module or binding to `root`
passes validation even though `root::x` then resolves to the root module, while a legitimate
rename to `crate` is refused. `compose-lsp/tests/protocol.rs:403` writes `crate::child::nested::value()`
into a module whose diagnostics the test never asserts, hiding that `crate::` is not a path head.

Fix sketch: expose the reserved path heads from `compose-resolve` or `compose-syntax` (a predicate
or constant) and use it in the language server; fix the fixture to use `root::` and assert the
child module's diagnostics.
