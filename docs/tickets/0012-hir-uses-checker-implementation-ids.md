# T-0012: HIR storage is indexed by the checker's implementation identities

Status: open

Severity: low-medium. Standards: layers and contracts (information hiding: lower-layer types
appear only deliberately and documented; typed identifiers: raw conversion at the owning seam).

`compose-ir/src/lib.rs:21-23` re-exports `compose-typeinfo`'s `ImplementationId`, `FieldSlot`,
`EvidenceParameterSlot`, `FunctionParameterSlot`, and `InterfaceMethodSlot` without documenting
them as part of the IR contract. `compose-ir/src/emit/hir/dispatch.rs:96-99` builds
`ImplementationId::from_index(index)` from the checker's order, and `compose-ir/src/hir.rs:32` and
`compose-ir/src/verify.rs:1203-1206` index `program.implementations` with that checker identity.

HIR's interchange order and identity are tied to the checker's implementation numbering, and
serialized HIR depends on `compose-typeinfo`'s representation.

Fix sketch: either document the re-exports as a deliberate part of the IR contract, or introduce
IR-owned identities (for example `HirImplementationId`) and translate at the emission seam.
