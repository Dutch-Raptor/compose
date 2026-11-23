# T-0017: `verify.rs` holds several cohesive units around a 500-line function

Status: open

Severity: medium. Standards: proportionality (oversized files that are several cohesive units);
layers and contracts (levels of abstraction).

`compose-ir/src/verify.rs` (1,916 lines) combines shared type and source checks (`36-261`), the
HIR verifier (`263-1303`), and the MIR verifier (`1305-1889`). `verify_hir_node` (`680-1186`)
covers every node kind behind `#[allow(clippy::too_many_lines)]`, and its `Call` arm alone spans
`866-1081`. The suppression's reason (an exhaustive, auditable table) holds for the `match`, not
for the per-target logic inlined into its arms.

Fix sketch: split into `verify/types.rs`, `verify/hir.rs`, and `verify/mir.rs`, alongside the
existing `dispatch` and `evidence` submodules; keep the exhaustive `match` but have each arm call
a per-kind function. Best done together with T-0016.
