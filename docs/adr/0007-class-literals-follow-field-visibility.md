# Class literals follow field visibility

Status: accepted.

Aggregate construction is permitted wherever every field of a class is visible. This
keeps public record-like classes concise without forcing boilerplate constructors,
while any private field closes external aggregate construction and lets the home module
enforce invariants through inherent constructors. Adding a private field is therefore
an intentional source-breaking change for external literal construction. Literal fields
may appear in any order and are evaluated left-to-right as written; a bare field name is
shorthand for a same-named value. Generic arguments are resolved by Compose's ordinary
inference process using all available constraints rather than a constructor-specific rule.
All initializers complete before allocation, so failed construction exposes no partial
instance and field expressions cannot refer to `self`.
