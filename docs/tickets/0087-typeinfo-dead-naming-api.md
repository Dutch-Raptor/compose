# T-0087: typeinfo carries dead naming API and a weaker duplicate of the parameter walk

Status: open

Severity: low. Standards: proportionality; layers and contracts (one implementation per decision).

- `Name::Source` and `Name::source` (`compose-typeinfo/src/intern.rs:9-27`) are unused outside the
  crate, and `TypeName` cannot hold them because `TypeName::new` always uses `Name::std`
  (`intern.rs:62-68`); the module documentation (`intern.rs:3-5`) still tells readers to use
  `Name::source`.
- `InterfaceName::new` (`intern.rs:88-90`) duplicates `InterfaceName::std` and has no callers.
- `TypeExpr::app` (`compose-typeinfo/src/semantic.rs:429-433`) passes through to a public variant
  and is used only by compose-types tests.
- `collect_parameters` (`compose-typeinfo/src/registry.rs:473-485`) skips `Fn` and `Projection`,
  while `coherence::parameters` (`compose-typeinfo/src/coherence.rs:75-96`) walks every variant, so
  an implementation whose target binds a parameter only inside a function type is reported as
  `UnboundParameter` (code confirmed; reachability through native metadata plausible).

Fix sketch: delete the dead API or make source names reachable; reuse `coherence::parameters` in
the registry.
