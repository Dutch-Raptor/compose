# Coding standards

This index and the chapters it links are the single source of truth for how code in this
repository is written and reviewed. Automated checks (rustfmt, Clippy, and
[`scripts/check.ps1`](scripts/README.md)) cover mechanical style; these chapters cover what
those checks cannot.

When writing or reviewing a change, read every chapter whose trigger the change meets and apply
its review checks.

## Principles

These standards are strategic: a change is finished when it works _and_ leaves the design at
least as good as it found it. The framing and much of the vocabulary come from John Ousterhout,
_A Philosophy of Software Design_. Two principles carry the rest:

1. **Misuse fails early and loudly.** Incorrect use of an abstraction is a compile error where
   possible; otherwise it is visibly the harder path, a failing test, or a loud runtime
   failure, in that order of preference.
2. **Reason locally through contracts.** Working on one part requires knowing only that part
   and the contracts of what it uses. Crates depend downward through small contracts, and each
   function body stays at one level of abstraction.

## Chapters

- [Misuse resistance](docs/standards/misuse-resistance.md): the enforcement ladder, explicit
  opt-outs, defects and diagnostics, assertions. Read for any code change.
- [Layers and contracts](docs/standards/layers-and-contracts.md): contracts, information
  hiding, depth, levels of abstraction, domain vocabulary, typed identifiers. Read for any code
  change.
- [Testing](docs/standards/testing.md): contract tests and implementation tests. Read for any
  code change.
- [Invariant ownership](docs/standards/invariant-ownership.md): read when a change adds or
  alters state that must stay consistent, or an operation that mutates it.
- [Compiler phase contracts](docs/standards/compiler-phases.md): read when a change adds or
  alters a semantic fact that one compiler phase produces and another consumes.
- [Comments, documentation, and workflow terminology](docs/standards/comments-and-docs.md):
  read when a change writes or alters comments, documentation, lint suppressions, TODOs, or
  identifiers named for a workflow role.
- [Design process](docs/standards/design-process.md): read before starting a change that adds
  a crate or public seam, adds a cross-phase semantic fact, or is hard to reverse, and whenever
  a change runs into a design flaw.

## Scope

The standards bind new code and the code a change touches. Report violations in untouched code
as pre-existing; fix them through a preparatory commit or a ticket as the design process
describes, rather than inside an unrelated change.

## Exceptions

A deliberate departure from a rule is recorded at the site, naming the chapter and the reason:

```rust
// Standards exception (misuse-resistance): <why the rule does not fit here>
```

When a rule itself proves wrong, amend its chapter in a commit of its own rather than
accumulating exceptions.

## Glossary

Chapters use these terms without redefining them. Add a term here when two or more chapters
use it.

**Defect**:
A bug in Compose's own code: a broken internal invariant or a state the code treats as
impossible. A defect fails loudly.

**Diagnostic**:
A report of a mistake in Compose source that a user wrote. The compiler reports it and
recovers.

**Contract**:
What consumers of an abstraction may rely on: its signature and its documentation comment.

**Contract test**:
A test that exercises an abstraction from outside, through its contract. It changes only when
the contract changes.

**Implementation test**:
An in-module white-box test of how code does its job. It changes freely with the
implementation.

**Invariant owner**:
The smallest cohesive type or module that keeps an invariant true and exposes the only
operations that change the state it covers.

**Seam**:
A boundary where one module's contract meets its consumers, and where translation between
their terms happens.

**Layer**:
A group of crates with one responsibility in the crate layer map. Dependencies point to lower
layers.

**Deep module**:
A module whose contract is small relative to the behavior and decisions it hides. A shallow
module's interface costs about as much to learn as its implementation.

**Information leakage**:
Knowledge of one design decision present on both sides of a seam, so changing the decision
forces changes on both sides.

**Change amplification**:
A change that concerns one module but forces edits in modules or layers that should not care.

**Enforcement ladder**:
The ranked ways to stop misuse of an abstraction, from unrepresentable to documentation only.

**Explicit opt-out**:
An entry point or type, named for what it skips (`*_unchecked`, `*_unverified`), through which
a caller takes over a responsibility the abstraction otherwise carries.

**Preparatory commit**:
A commit that fixes a design flaw without changing behavior, before the change that needed the
fix.

**Silent workaround**:
Code that bends around a known design flaw without fixing it and without a `TODO` naming a
ticket.
