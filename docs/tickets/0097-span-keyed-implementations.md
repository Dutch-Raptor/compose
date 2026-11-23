# T-0097: Implementation identity is routed through source spans, and overrides are keyed by member name

Status: open

Severity: medium. Standards: layers and contracts (typed identifiers; domain vocabulary: source
provenance does not determine semantic identity).

`compose-types/src/check/interfaces.rs:37-39` holds `sources: BTreeMap<Span, ImplementationId>` and
`members: BTreeMap<(ImplementationId, String), FunctionId>`; `implementation_at(span)`
(`interfaces.rs:150-152`) and lookups by `implementation.span()` (`check.rs:1753, 1812, 1909`) find
implementations again from AST spans, and overrides are found by spelling rather than by the
interface method's `FunctionId`. Both maps are public through `check/report.rs:146-150, 177-179`
(see T-0092). A synthesized or relocated implementation, or two implementations sharing a span
through recovery output, would alias. No failure was reproduced.

Fix sketch: key source implementations by their `ExprId` or a typed declaration ID and overrides by
`(ImplementationId, FunctionId of the contract method)`; keep spans as provenance only.
