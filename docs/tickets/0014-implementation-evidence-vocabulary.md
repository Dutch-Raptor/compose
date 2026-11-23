# T-0014: "Evidence", "proof", and "witness" name one IR concept, which CONTEXT.md lacks

Status: open

Severity: low. Standards: layers and contracts (domain vocabulary).

- `compose-ir/src/hir.rs:3-7` uses "proofs", "witness", and "evidence" for one concept;
  `hir.rs:347` declares `PackInterface { evidence }`, which `compose-ir/src/verify.rs:847` binds
  as `proof`; `compose-ir/src/emit/hir/evidence.rs:1-25` speaks of "selected proofs" and
  "complete checked proofs".
- `EvidencePlan`, `EvidenceRequirement`, and `MethodEvidenceSource` are public types with no
  CONTEXT.md entry. CONTEXT.md mentions "implementation evidence" in its Generic HIR entry
  without defining it, and defines "Implementation witness" as a runtime identity, while
  `InterfaceMethod::witness` (`hir.rs:70-71`) is a static requirement slot.

Fix sketch: add an "Implementation evidence" entry to CONTEXT.md (with _Avoid_: proof), reserve
"witness" for the runtime existential sense, and rename the IR identifiers accordingly.
