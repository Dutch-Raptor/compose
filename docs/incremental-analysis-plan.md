# Incremental analysis plan

This plan makes the syntax tree and the analysis built on it incremental: an edit
reparses only the affected region, keeps the identity of everything it did not touch,
and rechecks only the items whose inputs changed. It also moves context-dependent
syntax checks out of the parser so the parser can accept every well-formed shape.
Each milestone must compile independently and end with correctness, documentation,
and legibility passes. Behavior-preserving refactors land in separate commits from
behavioral changes.

## Core principles

- Validity is the absence of error diagnostics from every phase. `CheckedProgram`
  stays the only gate to lowering; no single phase is the validator.
- A syntax subtree is a function of its own text and the entry mode it was parsed
  under. Facts that depend on ancestors are computed outside the tree.
- Broken input (a required piece is missing or skipped) becomes an error node and
  an `Unknown` downstream. Well-formed input that is invalid in context parses to
  its ordinary node kind and is reported by validation without tainting analysis.
- Identity, location, and order are separate. A `NodeId` identifies a node, the
  tree supplies location, and source order comes from the tree, never from
  comparing ids.
- Dirtiness is derived. The edit is the only explicit mark; everything after it is
  content hashes and recorded reads. There are no mutable dirty flags.
- Incremental results equal from-scratch results. Every incremental path is tested
  differentially against a fresh run.
- Edge cases amend these principles. They must not introduce alternate paths.

## Facts this plan relies on

- The LSP applies each change to the document text, builds a new `Source` with
  `Source::new`, and runs the whole-program check
  (`compose-lsp/src/analysis.rs`, `compose-lsp/src/lib.rs`). Nothing is reused.
- `compose-project` already tracks coarse revisions: `SourceStore` has a
  monotonic `SourceRevision`, each `ModuleNode` records the revision it was loaded
  at, and `ModuleGraph::is_affected_by(path)` reports whether a path (including a
  missing alternative) can change a graph.
- `resolve_program` links names across files first (`ProgramIndex::link`, with an
  import frontier), then allocates a `SymbolId` for every declaration in index
  order, allocates alias symbols keyed by `Span`, and only then resolves each
  module's contents. `LinkedModule::bindings` is a module's complete name set.
- `TypeResolver` is body-local. Bodies share only an immutable
  `Arc<InterfaceEnvironment>` of interface contracts and implementation templates,
  and a test asserts that new solvers share no inference or evidence state.
- Body checking still writes into file-wide state: member and operator selections
  (`ExpressionState`, twelve call sites) and diagnostics (a file-wide
  `IdStore<DiagnosticId, _>` allocated in encounter order). `Unknown` causes are
  those `DiagnosticId`s.
- Two process-global allocators sit under semantic identity: `SymbolId::fresh()`
  for native declarations and `TypeIdentity::fresh()` for nominal names.
- `body_is_malformed` skips resolution and checking of a whole body when it
  contains any error node.
- `BTreeMap<ExprId, _>` iteration currently follows source order only because
  `ExprIdTable` allocates in preorder.

## Milestone 0: parser termination guarantee (done)

The parser returns on every input, and this follows from one loop primitive and the
parser's own bookkeeping rather than from each loop being written carefully. The
termination guarantee and its alternatives are recorded in ADR 0033.

- `Repeat` drives every list loop: `while repeat.next(p) { … }`. It takes its stop
  set explicitly and stops there or at the end of input. When the previous element
  left the position unchanged it consumes the current token, reporting
  `expected X, got K` unless an error is already reported at that position. Every
  iteration therefore starts at a later position or the loop stops, whatever the
  body does. Separators stayed in the loop bodies until Milestone 3 moved them into
  `Repeat`.
- Rules that loops call return `Parsed`, a `#[must_use]` outcome: `Complete` and
  `Recovered` consumed input (without and with a reported error) and carry a
  `Progress` value only the parser can construct, `Absent` consumed and reported
  nothing, and `Missing` consumed nothing but reported an error. `p.start()` returns
  a non-`Copy` `Start`, `wrap(&start, kind)` borrows it, and `p.finish(start)`
  consumes it and derives the outcome from whether the position moved and whether
  the error counter moved. A rule cannot choose its outcome, so no debug check of a
  rule's report is needed.
- `Missing` away from the stop set is treated like `Absent`: the loop consumes the
  token without a second error. `pattern_leaf` keeps reporting "expected a pattern",
  because `let`, `for`, and typed patterns rely on it.
- An error that consumes nothing at the position of the previous error becomes a
  note on it instead of a node. Merges count against the node budget, so a rule that
  keeps failing at one position cannot grow a note list without bound either.
- `insert_error_here`, `insert_error_before`, and `insert_error_at` carry no source
  text. Errors are appended after the current token's leading trivia, and `wrap`
  keeps them inside the node it wraps and moves the trivia after it. An empty error
  does not extend its parent's span.
- In debug builds the parser asserts at most 16 nodes per input byte plus 256, so a
  runaway loop panics inside the test that triggered it. Existing tests peak at two
  per byte.
- Loops that consume a token as their first step keep their form: `while
  p.eat_if(..)`, the `else` chain, the postfix-operator loop, and scanner lookahead.
  Plain skip loops use `recover_until`.

The three inputs that stalled (`{ (a) => a }`, `match (x) { (a) => 1 }`,
`let [(a)] = b`) now terminate with two to four errors each; the follow-on errors
are cascades for Milestone 3. Errors are bounded by construction to one per
significant token plus one at the end of input, which `assert_recovers` checks.
The removed per-loop guards (function parameters, use trees, statements) now
report one error where they reported two, using the `expected X, got K` form.

## Milestone 1: baseline and harness (done)

`compose-syntax/tests/corpus.rs` runs invariants over a corpus: no panic (any panic,
including a failed precondition assertion, is a parser bug), losslessness
(concatenated leaf text equals the source), and locality (the share of top-level
items that an edit elsewhere leaves unchanged at their shifted offset). The corpus
is every program in `examples/`, parsed as a module, the broken-program probes from
the parser-recovery handoff plus the three Milestone 0 stall inputs, parsed as
bodies, and token-level mutations of all of them: deleting a token, inserting one
before it, swapping it with the next, deleting a line, and truncating before a
token, at most 64 of each kind per source.

`compose-syntax/tests/corpus/baseline.txt` records the input count, the locality
share, the error count of every unmutated source, and every known panic and lossy
input. The test fails when the run differs in either direction, so a fix removes
lines and a regression adds them; `UPDATE_CORPUS_BASELINE=1` regenerates the file
for review.

Baseline at `34aed7a`: the workspace passes 728 tests with 45 ignored. The corpus
has 8,772 inputs, keeps 98.2% of untouched top-level items, has no lossy tree, and
has 76 panicking mutations, all failed `assert` preconditions or an out-of-bounds
index; `74657f4` fixes all of them. Four examples written without semicolons
(`boxes`, `closure`, `i_heard_you_like_parens`, `simple_maths`) report syntax
errors.

## Milestone 2: text-faithful error nodes (done)

Milestone 0 removed the copied text from `insert_error_here` and `insert_error_at`,
because the copy made a wrapped node's span reach backwards and misplaced later
errors. Error nodes carry no text and skipped tokens appear once, and the
Milestone 1 harness found no lossy tree on its first run, so the gate held without
further work. Content hashing and reparse both rely on it.

Gate: losslessness holds on the whole corpus with an empty known-violations list.

## Milestone 3: recovery foundation (done)

- The parser carries a recovery set: the tokens that rules around the current one
  can use. `Repeat` scopes it per element to the anchors and closers of the rules
  around the list, its stop set, its separator, and the anchors the list owns;
  `p.in_group(closer)` scopes it for groups that are not lists, such as
  parenthesized expressions and index access. Inside a group the separators of an
  enclosing list are dropped, because they cannot be reached without passing the
  group's closer. Statement and module item lists own `;`, `let`, `fn`, and `pub`.
  The keywords among them count only at the start of a line: on the same line a
  stray `let` is more likely a typo than the next statement, so it is consumed as
  an error.
- A rule that cannot continue at a token in the set leaves it in place: a missing
  expression becomes a zero-width error, and a block leaves a wrong closer to the
  rule waiting for it. `Repeat` stops instead of skipping such a token, and a
  missing separator before one ends the list silently, so the closer check reports
  the unclosed group once.
- `Repeat` owns separators. It reports an empty element, a missing separator, and a
  `;` or `.` between two elements on one line, which it reads as a mistyped `,`.
  In expression lists `.` is always parsed as field access first, so only `;` and
  type lists benefit.
- One error per position extends to consuming errors and unclosed delimiters: at a
  position that already has an error, both become notes on it.
- A statement that reported an error is not also missing its `;`. The missing-`;`
  error with its insertion fix is reported only when the next token starts a new
  line, is `}`, or starts a statement; any other token on the same line is
  reported where it stands.
- An error inserted after the last token used a one-byte span that could reach past
  the end of the source. `Span::after` now returns an empty span.
- A parenthesized pattern, which the grammar does not have, is consumed as one
  error, so the rule around it continues after the group.
- Trial parsing was not reintroduced; a missing separator uses the report-and-stop
  form.

Results: 20 of the 22 probes report one error, including the three Milestone 0
stall inputs, and the following `let` parses as its own item in all but one.
Locality rises from 98.2% to 98.6%. The four examples without semicolons report
fewer cascaded errors (`boxes` 17 to 15, `closure` 11 to 8,
`i_heard_you_like_parens` 5 to 4). Two probes miss the gate, each for a reason
outside this milestone:

- `foo({ let a = 1 + ), 2);` reports three errors. The `)` is a typo for `}`, which
  only delimiter matching from a token-tree lexer can tell.
- `let s = "hello;` runs the unclosed string to the end of the file and reports two
  errors. Ending an unterminated string at the line break, and handing the parser a
  string token that carries the error, is lexer work that no milestone covers yet.

Gate: each probe, including the three Milestone 0 stall inputs, reports one error,
the following `let` or `fn` parses as its own item, and the locality metric improves
on the Milestone 1 baseline. Met except for the two probes above.

## Milestone 4: total typed layer

Add `Expr::Error` and `Pattern::Error`. Defaults stop being `Unit`. Accessors find
children by slot relative to their delimiter or operator rather than `cast_first`
and `cast_last`, which currently alias siblings (`Binary::rhs`, `Unary::expr`,
`IndexAccess::index`). `LetBinding::initial_value` distinguishes absent from
erroneous. Syntax errors are registered with file-wide diagnostic ids so
`Expr::Error` maps to `Unknown` with that cause. `Recovered` and `Missing` gain a
proof value that only error insertion can construct, carried by `Expr::Error`.

Replace whole-body skipping with localized recovery: independent statements in a
body that contains an error are still resolved and checked, and the broken part
contributes `Unknown`. This is the largest behavioral change before Milestone 9.

Gate: a broken expression yields its syntax error only, with no follow-on type
error; `1 +` is no longer analysed as `1 + 1`; independent statements around an
error keep their types.

## Milestone 5: liberal shapes and validation

- One diagnostic collection per snapshot joins tree errors, validation
  diagnostics, and semantic diagnostics. `is_valid()` is the absence of errors, and
  the CLI and LSP both read from it.
- A validation walk over the tree, with parent context, reports well-formed but
  invalid shapes. It never mutates the tree, and its diagnostics do not taint
  analysis. Rules needing scope or semantics live in resolve or types instead.
- Shapes to accept, in order: `pub` on a block-local item (the language rules make
  it an error; a search found no existing diagnostic for it, so confirm where it
  is enforced today), a receiver on a free function, then the placement of
  assignment, `break`, `continue`, and `return`. Statements at module level wait
  until resolve and types define a reading for them.
- The formatter keeps declining files with tree errors only, so liberally parsed
  code still formats. Decide whether `tree-sitter-compose` widens too.

Gate: for each shape, it parses to the ordinary node kind, produces exactly one
validation diagnostic, leaves `body_is_malformed` false, is analysed under its
obvious reading, and formats.

## Milestone 6: stable node identity

Every node gets a `NodeId` from a document-owned allocator when it is created, and
reused nodes keep theirs. Ids are never reused. Steps, each independently
buildable:

1. Add `NodeId` beside `Span` in `SyntaxNode`; the parser takes the allocator.
   `convert_to_error` keeps the replaced node's id and the detached placeholder
   gets a reserved id.
2. Add a cached content hash per inner node that ignores ids, and make structural
   equality ignore ids. The `assert_parse_tree!` tests move to it.
3. Add `Source` APIs that resolve a node or (id, relative range) to a byte range,
   and migrate every `.range()` consumer to them: `compose-syntax` (25 sites),
   `compose-types` (15), `compose-lsp` (11), `compose-format` (6), `compose-library`
   (6), `compose-ir` (2), `compose-cli` (1). `Fix` and `PatchEngine` anchor to
   (id, relative range) and become absolute only when applied.
4. Replace `Span`-keyed maps with `NodeId`: `ProgramIndex::imports`,
   `alias_symbols`, `ImportBinding::span` and `target_binding`, and the maps in
   `compose-types`, `compose-library`, and `compose-ir`. `ExprIdTable` becomes a
   dense projection of `NodeId`s.
5. Remove stored absolute ranges from nodes. Replace every ordering that relied on
   `Span` or `ExprId` comparison with explicit source order, including diagnostic
   sorting and the `BTreeMap<ExprId, _>` iteration noted above.

Gate: existing tests pass at every step; parsing the same text twice gives equal
trees under structural equality and distinct ids; no consumer reads a byte range
off a node.

## Milestone 7: incremental reparse

`Source::edit(range, text)` applies an edit and returns a change record: the
reparsed byte range, the ids it replaced, and the nearest surviving ancestor.
Full-text updates derive one minimal edit from the common prefix and suffix.
Reparse boundaries start with function bodies and blocks; anything else falls back
to a full parse, which assigns fresh ids. Unchanged siblings keep their ids and
cached hashes.

Gate: a differential test applies random edit sequences to the corpus and requires
the incremental tree to equal a fresh parse structurally, while ids of untouched
siblings are unchanged. An edit that reproduces the previous content reports no
changed hash.

## Milestone 8: item-pure analysis

Behavior-preserving refactors so that an item's result depends only on its own
input and recorded reads:

1. Item-scoped diagnostics: each body or declaration owns its diagnostic ids, and
   `Unknown` causes referring to declaration diagnostics use stable ids. Evaluate
   the scoped-id helpers in `compose-utils` for this.
2. Member and operator selections are returned in the body's result instead of
   written into shared maps.
3. `SymbolId` derives from the declaring node's `NodeId` instead of encounter
   order in `resolver/state.rs` and `declare_program_symbols`.
4. Source type identities derive from the declaration instead of
   `TypeIdentity::fresh()`. Confirm native `SymbolId::fresh()` and library
   identities stay deterministic.
5. Separate cross-file linking and symbol declaration from per-body resolution, so
   a body resolves against its module's linked bindings and returns its own
   result.
6. Item header and body hashes: the header covers signature, generics, and bounds,
   and the body covers the block.

Gate: whole-program output (diagnostics and inferred types) for `examples/` and
`examples/type_inference/` is identical before and after each step.

## Milestone 9: recorded reads and verification

Each cached result carries the inputs it read, as keyed hashes:

- `SourceFile` (revision from `SourceStore`) and `ModuleGraph` (`is_affected_by`).
- `ItemHeader(id)` and `ItemBody(id)`.
- `ModuleBindings(module)`: a hash of the module's `LinkedModule` bindings and
  ambiguous names.
- `ImplIndex(package)`: a hash of the `InterfaceEnvironment`.
- `ExtensionActivation(module)` and the library declarations.

Linking stays whole-program and name-only: any change to a module's surface (item
names, visibility, `use`, `mod`) reruns `ProgramIndex::link`, and only modules whose
binding hash changed dirty their bodies. Reads are recorded inside private
accessors on the checker and resolver, so a body cannot read an input without
recording it. Verification walks recorded reads and compares hashes, with a
revision counter as a fast path and early cutoff when a recomputed value is equal.
Reverse edges are not stored.

Gate: the differential test extends to checking: after random edit sequences,
incremental diagnostics, types, and selections equal a from-scratch run. Counters
confirm a body-only edit rechecks one body, a comment edit rechecks none, a header
edit rechecks only dependents, and a `use` change rechecks only the bodies whose
lookups used the changed binding.

## Milestone 10: tooling

The LSP applies each `didChange` through `Source::edit` instead of rebuilding the
`Source`, feeds `SourceStore` revisions into verification, and republishes only
diagnostics that changed. Add id retirement and cache eviction. Add a reverse
dependents index only if measurement shows it is needed. Compare latency with the
Milestone 1 baseline.

## Dependencies between milestones

Milestones 0 through 5 run in order. Milestone 6 needs Milestone 2. Milestone 7
needs Milestone 6. Steps 1, 2, and 5 of Milestone 8 can start after Milestone 4;
steps 3 and 4 need Milestone 6. Milestone 9 needs Milestones 7 and 8. Milestone 10
is last.

## Decisions to settle

- Which nodes are reparse boundaries beyond function bodies and blocks, and whether
  balanced groups from a token-tree lexer become the boundary later.
- The list of liberal shapes, and the reading of statements at module level.
- Whether the shared diagnostic type lives in `compose-syntax` or a new crate.
- Granularity of `ImplIndex` and `ExtensionActivation`: package-wide hash first, a
  (type, name) index only if measurements justify it.
- Whether to build the read-recording layer in-house or adopt an existing
  framework. The LSP plan notes that compiler data may be thread-confined.
- Whether item identity needs matching against the old tree after a full reparse.

## Risks

- Milestone 6 touches every crate that reads a span; it should be split by crate.
- A missed read in Milestone 9 silently serves a stale result. The differential test
  and read-recording through private accessors are the mitigations.
- Package-wide implementation hashing invalidates many bodies on any implementation
  change until it is narrowed.
- Parser changes from Milestones 3 and 6 overlap; keep them in separate commits.
- `tree-sitter-compose` and the formatter must follow any liberal shape.
