# T-0086: Resolver body collection and symbol creation are repeated boilerplate

Status: open

Severity: low. Standards: proportionality; layers and contracts (helpers earn their keep).

- `resolve_code` takes six `Vec`s plus imports, built by the same six
  `body.children().filter_map(SyntaxNode::cast).collect()` chains at
  `compose-resolve/src/resolver.rs:574-582, 766-774, 1054-1062` and
  `compose-resolve/src/resolver/program.rs:476-484`.
- `Symbol::new` + `with_kind` + `insert` is repeated at `resolver.rs:101-116, 137-146, 152-160,
  170-178, 188-196, 243-251` and `program.rs:384-402, 424-433, 580-589`.
- `declare_classes`, `declare_interfaces`, and `declare_types` (`resolver.rs:835-849`) are thin
  wrappers.

Fix sketch: pass one item-scope view (T-0067) to `resolve_code`; add one `declare_global(name,
kind)` helper; inline the thin wrappers.
