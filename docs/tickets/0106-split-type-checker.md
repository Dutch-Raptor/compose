# T-0106: `check.rs` holds at least five cohesive units in one 2,741-line file

Status: open

Severity: medium. Standards: invariant ownership (split modules by ownership of behavior); layers
and contracts (levels of abstraction); proportionality.

`compose-types/src/check.rs` contains public report types (33-123), lexical visibility helpers
(125-175), `DeclaredType` walkers (272-402), annotation lowering (1029-1322), declaration
collection (561-937, 1324-1569), coherence registration (1571-1724), associated-type validation
(1726-1885), override validation (1917-2099), source discovery (2254-2369), and pipeline
orchestration (2371-2741), spread across `impl Checker<..>` blocks with different typestate
parameters, so a reader cannot tell which stage owns which operation. Within declaration
collection, `collect_extensions`, `collect_implementations`, and `collect_interfaces`
(`check.rs:2328-2369`) differ only in node type; the "type parameter is unconstrained" diagnostic
is built twice (`check.rs:1495-1520, 1628-1660`); and `TypeParams` is walked twice per declaration
(`check.rs:1545-1569`).

The crate as a whole is 12.2k lines of source plus 4.8k of tests; the other compose-types tickets
(T-0093, T-0101, T-0104, T-0105) remove much of the duplication that inflates it.

Fix sketch: as a behavior-free commit, split into `check/annotations.rs`, `check/collect.rs`,
`check/coherence.rs`, `check/overrides.rs`, and `check/pipeline.rs`, keeping `check.rs` as the
module root with the public types; then a generic `collect_outermost::<N: AstNode>`, one
`unconstrained_parameter_diagnostic`, and one pass returning `(id, name, span)`.
