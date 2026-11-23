# T-0062: `FixBuilder` drops patches it cannot build, and `Fix` exposes its invariants publicly

Status: open

Severity: medium. Standards: misuse resistance (swallowed failures); invariant ownership (mutation
paths bypass enforcing operations); layers and contracts (a public interface returns a type
consumers cannot name).

- `insert_before`, `insert_after`, `replace_node`, and `delete_node`
  (`compose-syntax/src/fix.rs:173-219`) discard `PatchError::SpanWithoutRange` with
  `_ = self.engine...`, while `insert_snippet_after` (`fix.rs:187-207`) returns `Result`. A fix
  built against a detached span (such as a T-0057 placeholder) silently loses that patch, and a
  multi-patch fix applies only part of its edit.
- Public `PatchEngine` methods return `Result<_, PatchError>` (`compose-syntax/src/patch.rs:147-198, 215-242`),
  but `compose-syntax/src/lib.rs:51` does not export `PatchError`, so `compose-library/src/diag.rs:88`
  and `compose-lsp/src/analysis.rs:1219` cannot name or match it.
- Every field of `Fix` (`fix.rs:119-131`) and `FixSnippet.patch` (`fix.rs:101-106`) is public,
  although `insert_snippet_after` alone enforces that the snippet indexes into `patches`, that the
  patch inserts the snippet text, and that a fix has at most one snippet. Any crate can construct
  or reorder a `Fix` whose snippet edit disagrees with its plain patch.

Fix sketch: have `FixBuilder` record failures and return `Result<Fix, PatchError>` from `build()`
(or `expect` attached targets); export `PatchError`; make the `Fix` fields private behind
accessors, constructible only through `FixBuilder`.
