# T-0105: About fifteen hand-written `TypeExpr` traversals duplicate typeinfo helpers and skip projections

Status: open

Severity: medium. Standards: proportionality (bespoke reimplementation); misuse resistance
(exhaustive matches in place of catch-all arms).

- `substitute_declared_type` (`compose-types/src/check.rs:375-402`) duplicates
  `compose_typeinfo::coherence::substitute` (`coherence.rs:32`).
- `declared_type_mentions` (`check.rs:272-286`) duplicates `coherence::parameters`
  (`coherence.rs:75`) but skips projections.
- Other walkers: `has_uncovered_parameter` (`check.rs:362-373`), `declared_type_has_projection`
  (`check.rs:298-310`), `model.rs:344-353`, `solver.rs:674-694`, `solver/inference.rs`
  (`normalized` 104, `establish` 499, `contains_unknown` 533, `learn_structure` 549, `depend_on` 579,
  `occurs` 608, `validate` 786), `check/associated.rs:120-161`, and the two matchers of T-0095.

Most use `_ =>` arms, so a new `TypeExpr` variant fails nowhere. Skipping projections in
`declared_type_mentions` is load-bearing and undocumented: `define_interface_method`
(`check.rs:884-892`) relies on it so `Self::Item` does not force `concrete fn`, which
`Iterator::next` needs. It also plausibly makes `constrained_declaration_parameters`
(`check.rs:314-350`) treat a parameter used only inside a projection as unconstrained.

Fix sketch: `children`, `try_map_children`, and `any_leaf` on `TypeExpr` in compose-typeinfo, with
the walkers rebuilt on them; delete `substitute_declared_type`; write the projection exemption as
an explicit, commented arm.
