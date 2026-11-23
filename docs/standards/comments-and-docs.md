# Comments, documentation, and workflow terminology

This chapter covers source comments, documentation comments (including crate- and
module-level documentation), test comments, lint suppressions, TODOs, and identifiers whose
names describe a value's role in a wider workflow.

## Document by role, not visibility

Document private modules, types, fields, and helpers to the same standard as public API when their
role or invariants are not self-evident. Visibility changes who may call an item, not how clearly a
maintainer should be able to understand it; omit comments only when the declaration already says
the whole thing without restating it.

## Own the knowledge

The code beside a comment is its subject. Describe behavior, invariants, preconditions, and
consequences owned by that code. Use terminology for roles that exist at that point in the
program.

A consumer may describe non-obvious behavior of any dependency when the local code genuinely
relies on it. Depth and documentation do not matter: if changing the dependency behavior
would affect the local code's correctness, safety, ordering, or result, and that reliance is
not clear from the code, API, or an established convention, document the assumption as an
implementation comment.

A dependency describes consumers through its contract. State the obligations a caller must
meet and the results or consequences callers can observe. Describe a particular consumer's
workflow or mapping at that consuming seam.

Use this change-locality test when ownership is unclear: if a comment can become false while
the code it accompanies remains correct and unchanged, the comment probably describes a
consumer rather than the local contract.

## Documentation comments state contracts

A documentation comment states what callers may rely on: the symbol's behavior, supported
consequences, guarantees, and prerequisites. Start with the identifier and use the present
tense; for a boolean, prefer `reports whether`.

Describe the contract the code actually enforces. Qualify each claim so it remains true
across supported inputs and outcomes, and never promise validation or behavior the code does
not provide.

State caller-visible properties without explaining how the implementation achieves them.
For example, `Sort scales as O(n log n) with input size` exposes a supported consequence;
`Sort uses quicksort` exposes its implementation. Changing a documented consequence is a
breaking code change; review affected callers and update the documentation as part of the
change.

Keep internal mechanisms, purely internal invariants, design rationale, development history,
and roadmap out of documentation comments. Put implementation reasoning beside the code it
explains, history and broader rationale in the commit or PR description, and planned work in
a `TODO` that names its [ticket](../tickets/README.md), such as `TODO(T-0001): ...`.

## Teach through documentation

Documentation teaches readers how to use the project, not merely what symbols exist. Explain
the purpose of an API, where it fits, its normal entry points, and the sequence or relationship
a caller needs to use it successfully.

Crate- and module-level documentation carries the primary orientation burden. It explains
what the crate or module is for, how its main concepts fit together, and where a reader should
start. Keep that overview at the abstraction level exposed by the crate or module; leave the
implementation tour to implementation comments and design documents.

Usage examples are encouraged wherever they make setup, composition, expected results, or
edge behavior clearer. Prefer small, realistic, runnable examples and Rust doctests when
practical. Show the normal path first, include the imports and context needed to understand
it, and explain any surprising result. An example demonstrates the documented contract; it
does not replace prose that callers need in order to choose or use the API safely.

## Implementation comments explain local code

Use implementation comments for non-obvious details, invariants, hazards, rationale, and
assumptions about dependencies. Place a dependency mapping or consumer-specific decision at
the consuming seam that performs it.

When a relied-upon constraint comes from another system or standard, anchor it to a checkable
source when one exists, such as an API contract, database constraint, or numbered standard
clause. Every lint suppression states why it is safe or necessary.

State assumptions about incoming values as preconditions rather than claims about how a
particular caller establishes them. Where two components share an invariant, each component
documents the part it owns; use a test to establish the end-to-end relationship.

Comment a test when a reader would reasonably ask why it exists, such as when it appears
redundant but is not or when coverage is intentionally split elsewhere. Describe only the
scenario the test constructs and behavior it directly exercises; avoid narrating setup and
assertions already expressed by the test. Keep broader production claims within what the
test establishes or observes.

## Put workflow terms where the role begins

Name a value for the role it has in the code that owns it. A configuration becomes an
authorization candidate where authorization scanning begins; an ordinary page request does
not become a `candidatePage` merely because a later function uses its results as candidates.

The same boundary applies to interfaces. A repository interface may use `candidate` only when
candidate selection is intentionally part of its contract, not because its returned values
later participate in a consumer's candidate scan.

## Write until the contract or explanation is complete

Clarity and completeness determine comment length. Document caller-relevant behavior,
consequences, and prerequisites even when they are testable, such as inputs that cause a
panic. Where practical, use tests to verify the documented contract; tests complement rather
than replace documentation that callers need to use a symbol safely. For implementation
details, add a comment when the code and tests leave behavior, intent, or a relied-upon
assumption non-obvious or ambiguous. Nearby declarations that already state the complete
local contract need no broader summary.

## Review checks

During review, check every changed symbol's documentation comment, nearby implementation and
test comments, and each comment or identifier that uses renamed terminology. Re-check TODOs
affected by the change: delete completed ones, update their ticket references when the
remaining work moves to another ticket, and remove any that name a ticket marked done.

Review is complete when documentation covers the caller-relevant behavior needed to use each
symbol safely, implementation comments add information not already clear from the code, API, or
an established convention, and every assertion belongs at that seam and would need
reconsideration when the code or contract it describes changes.
