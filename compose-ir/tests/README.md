# IR contract fixtures

Use `support::program(source)` for supported source features. Every call checks the source,
emits HIR, verifies it, serializes and deserializes it, verifies the restored HIR, and compares
both serialized facts and printed forms. The returned program is the restored form.

Keep feature-specific semantic assertions in the calling test. In particular, changing binder
order, proof sources, implementation routes, or normalized arguments needs assertions that
distinguish the correct result from a merely well-formed one.

Use `support::checked(source)` only for tests targeting an earlier seam or explicitly asserting
an unsupported HIR construct. An unsupported-feature test must first establish successful
checking, then match `emit::Error::Unsupported` and its specific construct. It is not a substitute
for a supported-feature fixture.

Hand-built IR and deliberate corruptions remain appropriate for verifier rejection tests.
Start source-derived corruption tests from `support::program` so a setup failure cannot be
mistaken for the intended rejection. Keep HIR acceptance separate from MIR or execution support.
