# Repository instructions

For code reviews, read and apply [Review standards](CODING_STANDARDS.md).

For diffs, source windows, and search matches, use the bounded
[inspection command](scripts/README.md#bounded-inspection). Refresh the target window before patching.

## Comments and documentation

When writing or reviewing source comments, documentation comments (including crate- and
module-level documentation), comment-influenced terminology, workflow-role identifiers,
test comments, lint suppressions, or TODOs, read and apply
[Source comments and workflow terminology](docs/source-comments-and-workflow-terminology.md).
It is the repository's source of truth for those changes.

Document private modules, types, fields, and helpers to the same standard as public API when their
role or invariants are not self-evident. Visibility changes who may call an item, not how clearly a
maintainer should be able to understand it; omit comments only when the declaration already says
the whole thing without restating it.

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

## Invariant ownership

Keep invariant-bearing state private to the smallest cohesive type that can enforce its
invariants. Expose domain operations and immutable views; update related indexes together.
Split large types and modules by ownership of behavior and invariants, within reason.

## Readability

Choose direct operations or iterator composition according to the clarity of the particular
case. For simple comparisons, prefer an explicit comparison when an iterator obscures the
operation; use iterators when they make the transformation easier to understand.

## Commits

Commit requested changes in logical, independently buildable steps. Keep distinct migrations
separate from behavioral changes when they can be verified independently.
