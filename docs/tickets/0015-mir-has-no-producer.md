# T-0015: MIR and monomorphisation exist with no producer or consumer

Status: open

Severity: medium. Standards: layers and contracts (depth and generality: no surface without
expected use); compiler phases (report completion at the stage actually exercised).

About 850 lines serve a stage nothing produces yet: `compose-ir/src/mir.rs` (220 lines),
`compose-ir/src/monomorphise.rs` (types only, no functions), the MIR verifier
(`compose-ir/src/verify.rs:1305-1889`), the MIR printer (`compose-ir/src/print.rs:84-124`), and the
MIR identities (`compose-ir/src/ids.rs:44-70`). `compose-ir/src/lib.rs:4-7` advertises
`verify_mir` as part of the crate contract.

Because only hand-built programs exercise it, the MIR verifier's gaps go unnoticed: it does not
check `AllocateClass` field count or types (`verify.rs:1731-1734`; MIR has no class layouts),
vtable slot range or signatures (`1796-1803`, `1463-1478`), external instances (`1804-1806`), or
closure capture types (`1808-1833`). Values are numbered across all blocks (`mir.rs:43-53`), so
reordering blocks silently renumbers every value. Every HIR change risks parallel MIR edits.

Fix sketch: either remove MIR, monomorphisation, and `verify_mir` until the lowering milestone
produces MIR, or mark the module provisional, drop `verify_mir` from the crate-level contract,
and list the known verifier gaps here until a producer exists.
