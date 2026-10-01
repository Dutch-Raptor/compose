# Lambdas capture immutable binding snapshots implicitly

Compose lambdas automatically capture resolved free locals and parameters when the lambda
is created, using ordinary value semantics; the language has no capture-list syntax. A
captured binding cannot be rebound, but identity-preserving class values and box handles
retain their ordinary sharing behavior, so a box is the explicit mechanism for sharing
mutable state between a lambda and its outer scope. This removes repetitive dependency
lists without introducing inferred mutable binding capture or a reference mode that the
type system cannot yet validate.

## Consequences

The resolver discovers captures by symbol identity and propagates nested lambda
requirements through intervening lambdas. Assignment to a captured binding is rejected
with a suggestion to create a mutable lambda-local copy; capture-list syntax and the
missing-capture diagnostic are removed.
