# T-0093: Member applicability and "inherent wins" are implemented three times, and the copies differ

Status: open

Severity: high. Standards: layers and contracts (one decision, one owner; depth); proportionality.

Body checking (`compose-types/src/body/members.rs:209-262`: `method_candidates`, the inherent
filter, `method_owner_applies`), editor discovery (`check/report.rs:296-375`: `receiver_members`,
`member_applies`, commented "as they do at calls"), and associated paths
(`body/associated.rs:143-172`) each decide whether a member applies to a receiver: interface
visibility, evidence, extension visibility, primitive owners, and inherent precedence. They already
disagree: `report.rs:365` filters concrete members out unless the receiver has full evidence, and
`members.rs:248-253` does not, so completion (`compose-lsp/src/analysis.rs:243`) can offer or omit
members that body checking resolves differently. Any change to the CONTEXT.md rules for interface
member lookup or extension use must be made three times.

Fix sketch: one lookup module over `Checker` and `FileDeclarations` that returns candidates with
the reason each was included or excluded; body checking and `receiver_members` call it, and the
editor applies its concrete-evidence filter on top, explicitly.
