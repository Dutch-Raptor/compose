# T-0039: `compose-lsp/src/analysis.rs` holds several feature modules in one file

Status: open

Severity: low-medium. Standards: proportionality (oversized files that are several cohesive
units).

`compose-lsp/src/analysis.rs` (about 1,550 lines) makes `Document` own checking (`264-328`),
diagnostics, reports, and code actions (`353-451`, `1167-1243`), navigation and references
(`453-508`, `1137-1165`), rename including filesystem module moves (`510-851`), hover
(`853-1135`), and completion (`202-263`).

Fix sketch: split into feature modules over a shared `Document` view; rename, at about 350 lines
with filesystem logic, stands alone. Best done together with T-0024 and T-0028.
