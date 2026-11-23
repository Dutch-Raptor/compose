# Layers and contracts

## Typed identifiers

Represent semantic identities and domain-specific positions with role-specific newtypes rather
than primitive integers. Reuse the typed-ID allocation and dense-index helpers in `compose-utils`;
when an ID pattern recurs across crates, extend the shared helper instead of duplicating its
representation or allocation mechanics. Keep raw numeric conversion at representation seams owned
by the module that stores or serializes the IDs.

## Levels of abstraction

Keep each function focused on one level of abstraction where practical. Put mechanics such as
backing-number allocation, counter advancement, and representation conversion behind the module
that owns their invariants so domain workflows operate in domain terms. This is a guideline, not a
rule: keep mechanics colocated when the resulting locality or clarity is more valuable than an
additional seam, and make that tradeoff deliberately.

## Readability

Choose direct operations or iterator composition according to the clarity of the particular
case. For simple comparisons, prefer an explicit comparison when an iterator obscures the
operation; use iterators when they make the transformation easier to understand.
