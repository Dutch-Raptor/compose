# T-0099: Whether an interface member is dynamic or concrete is computed in four places

Status: open

Severity: medium. Standards: invariant ownership (one owner of the classification);
proportionality.

- `compose-types/src/check/interfaces.rs:97-102`: library interfaces, on one rustfmt-defeating
  line, with `.unwrap_or_default()` for interface parameters when no template is found.
- `check.rs:843, 876-895`: source interfaces, computed from the syntax.
- `check.rs:494-518`: `has_dynamic_member` recomputes it from signature bounds instead of reading
  `InterfaceLayout::dynamic_methods`.
- `check/report.rs:403-416`: public `is_concrete_member`, recomputed from bounds again.

The W0002 warning, the vtable layout, editor completion, and checking can disagree whenever the
rule changes (ADR 0019, ADR 0021).

Fix sketch: classify once when the interface is defined; answer `has_dynamic_member` and
`is_concrete_member` from `InterfaceLayout`; assert that the library template exists.
