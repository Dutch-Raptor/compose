# T-0112: The IR builds function names itself instead of using the resolver's qualified names

Status: open

Severity: medium. Standards: layers and contracts (one decision, one owner); misuse resistance
(masking a defect with a default).

`ResolutionResult::qualified_name` (`compose-resolve/src/resolver/result.rs:145-159`;
`resolver/program.rs:1224-1235`) is documented as "the name downstream phases use to identify
`symbol`" and returns root-qualified paths such as `root::shapes::Point`.
`compose-ir/src/emit/hir.rs:349-369` instead looks up the short resolver module name
(`compose-resolve/src/module.rs:17-18`) by linear search, defaults to `"root"`, and formats
`{module}::{name}`. IR names diverge from diagnostic names, `a::util::f` and `b::util::f` get the
same HIR name (observable harm plausible), and the `"root"` fallback hides a missing-module defect.

Fix sketch: use `resolution.qualified_name(symbol)` and treat `None` as a defect.
