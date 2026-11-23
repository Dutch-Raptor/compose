# Layers and contracts

Working on one part of Compose requires knowing only that part and the contracts of what it
uses. Layers, contracts, and depth keep that true: a reader never needs another module's
internals, and a change stays inside the module it concerns.

## Layer map

Workspace crates are grouped into layers. A crate depends only on lower layers and on crates
listed before it in its own layer. The `[workspace.metadata.layering]` table in the root
`Cargo.toml` assigns every crate to a layer, and `scripts/check.ps1` enforces the rules below.

| Layer | Responsibility |
|---|---|
| `foundation` | Shared mechanics and cross-phase identities: typed IDs, the error-code registry, procedural macros, type identities. |
| `source` | Parsing, and source and project structure. |
| `language-core` | Core definitions, the native library, the VM, and `World` host services. |
| `semantics` | Name resolution, then type checking. |
| `ir` | Typed IR emission and verification. |
| `tools` | Developer tooling over the pipeline: formatting, documentation, the language server. |
| `hosts` | Entry points and embedders: the CLI, WebAssembly, the site server, the documentation book. |

Two side layers sit outside the order:

- **Test tooling** supplies fixtures and staged-test harnesses. A crate takes it as a
  dev-dependency or as an optional dependency behind a `fixture` feature. Crates listed as
  documentation testers, whose job includes staged testing of documentation, may also take it
  as a normal dependency.
- **Vendored** crates are forks of third-party code. Any crate may depend on them. The
  standards do not apply inside them; keep changes to them minimal and mark each as a fork
  patch. Their types count as third-party types at seams.

A new crate is placed in the table in the change that adds it. Module dependencies inside a
crate follow the same downward direction; review checks them.

## Contracts

A consumer relies on an abstraction's contract and nothing else. When correct use requires
reading the implementation, or knowing something the contract leaves unsaid, the finding is
against the abstraction: state the missing contract, shrink it, or make the trap unrepresentable
as [misuse resistance](misuse-resistance.md) describes. Fix the abstraction, not the consumer.

Change amplification is a design finding even when every edited line is correct. It shows that a
decision has leaked across a seam; move the decision behind the seam that owns it.

## Information hiding at seams

A layer's public interface speaks that layer's terms.

- A lower layer's types appear in it only when they are deliberately part of the contract, and
  the documentation comment says so.
- A third-party type crosses a layer's public interface only in the layer that is the adapter
  for that dependency. Re-exporting a whole dependency crate is leakage unless the layer is its
  adapter.
- Each layer defines its own error types and translates lower-layer errors at its seam.

## Depth and generality

Prefer deep modules: a small contract over substantial hidden behavior. Shape each interface
around the domain concept it represents rather than around the single caller that prompted it.

Build operations beyond today's callers when they are cheap, clearly improve the abstraction's
shape, or are reasonably expected to be needed, and weigh them against other work. The goal is a
well-built abstraction for this application; extension points, flags, and configuration with no
expected use stay out.

## Levels of abstraction

Keep each function body at one level of abstraction where practical. Put mechanics such as
backing-number allocation, counter advancement, and representation conversion behind the module
that owns their invariants so domain workflows operate in domain terms. This is a guideline, not a
rule: keep mechanics colocated when the resulting locality or clarity is more valuable than an
additional seam, and make that tradeoff deliberately.

Every extracted function earns its name by hiding a decision or mechanism its callers no longer
need to think about. A helper that only forwards to another call, or that wraps a few lines its
caller would read just as clearly inline, adds interface without hiding anything; keep those
lines inline. Judge size by cohesion, not by a line or field count.

## Domain vocabulary

Identifiers for Compose language concepts use the term [CONTEXT.md](../../CONTEXT.md) defines,
never an alias it lists under _Avoid_. A change that gives a new language concept a type or
module adds the concept's CONTEXT.md entry in the same change.

## Typed identifiers

Represent semantic identities and domain-specific positions with role-specific newtypes rather
than primitive integers. Reuse the typed-ID allocation and dense-index helpers in `compose-utils`;
when an ID pattern recurs across crates, extend the shared helper instead of duplicating its
representation or allocation mechanics. Keep raw numeric conversion at representation seams owned
by the module that stores or serializes the IDs.

## Readability

Choose direct operations or iterator composition according to the clarity of the particular
case. For simple comparisons, prefer an explicit comparison when an iterator obscures the
operation; use iterators when they make the transformation easier to understand.

## Review checks

1. For each changed seam, check that consumers use only its contract. Report each dependence on
   internals or unstated behavior as a finding against the abstraction.
2. Report change amplification: edits in modules or layers that the change should not concern.
3. Check that public interfaces expose lower-layer and third-party types only deliberately, and
   that errors are translated at seams.
4. Report extracted helpers and pass-through methods that hide nothing, and function bodies
   that mix levels of abstraction without a deliberate tradeoff.
5. Check new identifiers for language concepts against CONTEXT.md.
6. Check that module dependencies inside a changed crate point from higher-level workflows to
   lower-level mechanics, never back.

Review is complete when every changed seam is usable from its contract alone, and every finding
names the abstraction that should change.
