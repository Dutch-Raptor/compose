# T-0069: Nested scopes with the same source overwrite each other, losing branch and loop body scopes

Status: open

Severity: high. Standards: invariant ownership (correlated indexes); misuse resistance (masking a
defect); testing (no contract test for scope output).

The `if`, `else if`, `else`, `while`, `for`, and match-arm helpers
(`compose-resolve/src/resolver.rs:653-663, 672-682, 685-695, 703-713, 720-734, 799-804`) open a
lexical scope keyed by the body's span and then call `resolve_expression` on the same
`CodeBlock`, which opens a second scope with the same `ScopeSource` (`resolver.rs:568-573`). The
store inserts into an `FxHashMap<ScopeSource, Scope>` and ignores the replaced value
(`compose-resolve/src/scope.rs:244, 286, 317`). The inner scope, which holds the block's `let`s,
local items, and imports, exits first and is then overwritten by the outer one, so
`ResolutionResult::scopes`, `scope`, and `scope_at` (`resolver/result.rs:89-102`) never see it.
Scopes nested inside it keep a parent `ScopeId` that no longer exists, so `scope_chain`
(`result.rs:224-228`) stops early and never reaches function or module bindings.

Consumers are `interface_visible` and `symbol_visible` (`compose-types/src/check.rs:129-174`), used
for interface member lookup (`compose-types/src/body/members.rs:253`, `check/report.rs:360`,
`body/associated.rs:165`) and extension visibility. Inside such a body they can wrongly report an
imported interface or module extension as not visible. The mechanism is confirmed; the end-to-end
lookup failure was traced, not executed.

The root cause is that `ExprIdTable` is keyed by `Span` (`compose-resolve/src/expr_id.rs:85-109`),
so a wrapper node and the node it wraps share one `ExprId`, while its documentation says the ID is
"assigned to a syntax node" (see T-0085).

Fix sketch: give each scope a unique source (key retained scopes by `ScopeId`, or let the branch
helpers call `resolve_code` on the block directly); assert that each insert is new; add a contract
test that `scope_at` inside an `if` body returns a scope holding the block's `let`.
