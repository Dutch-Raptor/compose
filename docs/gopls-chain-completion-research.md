# Gopls chain completion prior art

Research date: 2026-09-30. Assumption: the user's “golsp” refers to Go's `gopls`. This note does not revise agreed Compose decisions.

## Current documented behavior

Gopls describes deep completion using the example of suggesting `x.str` inside an argument expression. Completion of unimported packages is a distinct internal option. [Current settings source](https://github.com/golang/tools/blob/master/gopls/internal/settings/settings.go)

Its documented completion budget is a soft latency goal, defaulting to 100ms; scope narrows as time runs out. Call insertion can depend on the expected expression result type. These statements are not worst-case latency guarantees. [Gopls settings](https://go.dev/gopls/settings#completionBudget)

The versioned v0.23.0 completion API exposes a three-result deep-completion limit, depth and score metadata, and additional text edits for operations such as imports. This establishes a small ranked shortlist, not Compose's proposed ten-result limit. [Versioned completion API](https://pkg.go.dev/golang.org/x/tools/gopls@v0.23.0/internal/golang/completion)

## Historical implementation evidence

Current implementation files could not be fetched through available browsing routes. The following immutable official source snapshots were available as indexed source text. They are useful algorithmic prior art, **not claims about the present release's exact implementation**.

In snapshot `e0b9cf74`, deep search uses a breadth-first queue. It visits fields, methods and package members, and follows zero-argument functions with one result. It skips unknown-type expansion and inaccessible members. Root objects are deduplicated, while repeated objects within an individual chain prevent cycles; globally deduplicating member objects is deliberately avoided so `foo.Baz` and `bar.Baz` can both survive. Candidate import metadata is propagated to descendant lookup. Periodic checks close expansion near budget exhaustion and observe context cancellation. This does not establish exhaustive deep search over unimported packages. [Historical deep search source](https://go.googlesource.com/tools/+/e0b9cf74f60215fbb96eab9fc3c7e2ee2de2df71/internal/lsp/source/completion/deep_completion.go)

Snapshot `a1f7ab68` tracks the best few deep scores to avoid processing low-ranked results. Its path penalty favors shallower candidates and penalizes traversed calls slightly more. Its periodic budget checks stop search once time is exceeded and stop enqueueing earlier. [Historical ranking source](https://go.googlesource.com/tools/+/a1f7ab681ec05ab95fdda53cc3581c46fafca74b/internal/lsp/source/completion/deep_completion.go)

## Compose implications and recommendations

The agreed initial contract remains: at most two member steps, 256 expansions, ten chain results, and a 10ms chain-search budget; start from visible values, traverse fields and zero-argument methods already available, and exclude Never. Unavailable imports and inactive extensions remain outside chain traversal. These limits are Compose decisions, not parameters copied from gopls.

Prior art supports bounded graph search rather than generated string guesses. Recommended implementation details, subject to the plan's final wording:

- Use a deterministic breadth-first frontier so short chains are considered first. Define an expansion precisely as examining a typed edge, including candidates later rejected; also cap queued work so a wide class cannot allocate an unlimited frontier before the next check.
- Preserve distinct receiver paths. Key duplicate results by starting binding identity, resolved member/provider sequence, inserted expression, and instantiated type arguments—not merely terminal member name or result type. Do not globally collapse equal-type nodes: `billing.address` and `shipping.address` may both matter. A two-step bound already guarantees termination; cycle pruning should not accidentally suppress legitimate short paths.
- Track calls separately from member depth. Prefer field-only chains when other relevance is equal. Neither analysis nor ranking may execute a method; zero arguments does not imply purity, cheap execution, or freedom from panic. Parentheses in the accepted text must honestly expose that a call is being inserted.
- Check cancellation/deadline at every expansion, before costly solver work, and inside cancellable solver work where feasible. Keep direct completion independent of the chain budget. The 10ms cutoff is a stop-work goal for chain exploration, not a promise for the complete LSP round trip or an uninterruptible individual operation.
- Isolate speculative compatibility checks so exploring one chain cannot bind shared inference variables and alter the next candidate. Use the checker-owned accessibility, active-extension, bound and coercion rules; do not recreate them in a second LSP-only type system.
- Keep the top ten by a stable ranking with deterministic ties; stopping after the first ten valid paths biases results toward iteration order. Treat the 256/10ms limits as stopping exploration, not making the search exhaustive.
- Test distinct same-member paths, wide fan-out, recursive class fields, generic substitutions, Never-returning edges, unavailable extensions, cancellation, and identical output ordering under a fake clock. Real elapsed-time tests should measure behavior without asserting unsupported universal performance guarantees.

No evidence found requires widening the agreed chain grammar or adding imports during chain search. Future unimported chain discovery should be considered separately because it combines semantic search with import/activation planning and a broader index.
