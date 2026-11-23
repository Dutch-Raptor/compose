# T-0098: Type diagnostic presentation is split across two modules, and the public conversions disagree

Status: open

Severity: medium. Standards: layers and contracts (one decision, one owner); comments and
documentation (the contract matches behavior).

`compose-types/src/diagnostics.rs:198-223` adds a "require `T: concrete I`" hint for
`MissingImplementation { concrete: true, Missing }`; `check/report.rs:440-505`
(`source_diagnostics`) then rewrites the same payload: it replaces the message, clears that hint,
sets code E0401, and adds a fix. `CheckDiagnostic::to_source_diagnostic` (`check.rs:42-51`) and
`TypeDiagnostic::to_source_diagnostic` (`diagnostics.rs:108-112`, "Presentation only") are public
conversions that skip both symbol names and the E0401 rewrite, and no crate outside compose-types
calls them. A consumer that renders `messages().errors()` through the public conversion gets
different text and no code. See T-0037 for the host-side duplication.

Fix sketch: one rendering entry point that takes the symbol table and the ordinary-bound sites;
move the E0401 specialization into `diagnostics.rs`; remove the context-free conversions or make
them crate-private.
