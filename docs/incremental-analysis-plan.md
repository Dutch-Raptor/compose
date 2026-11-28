# Incremental analysis plan

This plan makes the syntax tree and the analysis built on it incremental: an edit
reparses only the affected region, keeps the identity of everything it did not touch,
and rechecks only the items whose inputs changed. It also moves checks of forbidden
forms that have one obvious reading out of the parser, so analysis keeps reading them
(ADR 0037).
Each milestone must compile independently and end with correctness, documentation,
and legibility passes. Behavior-preserving refactors land in separate commits from
behavioral changes.

## Core principles

- Validity is the absence of error diagnostics from every phase. `CheckedProgram`
  stays the only gate to lowering; no single phase is the validator.
- A syntax subtree is a function of its own text and the entry mode it was parsed
  under. Facts that depend on ancestors are computed outside the tree.
- Broken input (a required piece is missing or skipped) becomes an error node and
  an `Unknown` downstream. A liberal shape, a forbidden form with one obvious
  reading, parses to its ordinary node kind and is reported by validation without
  tainting analysis.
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
- Until Milestone 4, `body_is_malformed` skipped resolution and checking of a whole
  body when it contained any error node.
- `BTreeMap<ExprId, _>` iteration currently follows source order only because
  `ExprIdTable` allocates in preorder.
- One collection already joins every diagnostic: `register_frontend_diagnostics`
  records parser, linking, and resolver errors in the same `FileCheckResult` as type
  diagnostics, the CLI and the LSP read only that result, and `is_valid()` is the
  absence of errors in it.
- The formatter declines only on syntax errors, and it refuses any output whose
  tokens differ from the input's, so it formats every tree without syntax errors as
  written.
- `tree-sitter-compose` is a tolerant editor grammar whose items include loose
  tokens, so it already accepts `pub` and `let` anywhere and `self` in any parameter
  list. Nothing compares it with `compose-syntax`.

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
  parenthesized expressions and index access. Milestone 6 moved this scoping into
  the groups themselves and took the closers out. Inside a group the separators of an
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

## Milestone 4: total typed layer (done)

- `Expr::Error` and `Pattern::Error` wrap `ErrorNode`, the typed view of an error the
  parser reported where the grammar requires a piece. Only slot accessors produce
  them: casting a node to `Expr` or `Pattern` still rejects error nodes, so list
  views keep skipping errors between their elements. Neither type has a default.
- Accessors read their piece from its slot, the children between the delimiters or
  operator that bound it. A slot without the piece yields its first error; an empty
  slot yields the owner's last error, or the owner itself when the error lies
  outside it, in which case `ErrorNode::error` is `None`. The right operand of
  `1 +` is an error, `LetBinding::initial_value` is `None` only without `=`, and
  `Args::items` keeps an empty argument slot, so `f(1, , 3)` still has three
  arguments. Names that can go missing have `try_` accessors.
- The checker types an error view as `Unknown`, caused by the parser's diagnostic for
  the first error inside it (`Checker::syntax_cause`), so nothing that uses the
  value reports again. The resolver ignores error views.
- `body_is_malformed` is gone: every body is resolved and checked. Checks that a
  broken node no longer supports defer to its syntax error: the argument count of a
  broken argument list (the call takes the callee's result, and the inference holes
  this leaves are excused by the error through `TypeResolver::excuse`), missing
  fields in a broken class literal, a missing member name, a binding that lost its
  `=`, a parameter that lost its name, and a function that lost its body.
- A class, interface, extension, or field that lost its name, and an implementation
  without a target, declare nothing. They panicked in the resolver on ten corpus
  mutations even while bodies were skipped.
- The proof value on `Recovered` and `Missing` was not built. An `ErrorNode` can only
  be made from an error node in the tree, which only the parser creates, so analysis
  cannot invent an `Expr::Error`; a parser-side proof would repeat what the tree
  already shows.

`compose-types/tests/recovery_corpus.rs` measures the milestone. It checks 11 broken
probes and up to 24 mutations of each kind (deleting a token, deleting a line,
truncating) of every example in full, and counts follow-on diagnostics, the
non-syntax diagnostics of an input with syntax errors, and cascades, the follow-on
diagnostics inside the innermost broken statement. It lists each probe's follow-on
messages and how often each cascade message occurs.
`compose-types/tests/recovery/baseline.txt` records the run, and
`UPDATE_RECOVERY_BASELINE=1` regenerates it.

Results: of 840 broken inputs, the skipping checker reported 2051 follow-on
diagnostics, nothing at all for the probes, and panicked on ten. Now none panics,
and they report 2713 follow-on diagnostics, 250 of them cascades. The probes report
only their syntax error, except where a statement around it or the broken
statement itself is wrong regardless of the missing piece: `let y: Str = x` after
`let x = 1 +`, whose sum is an `Int` whatever its operand, `"a" + `, and index
access, which static checking does not support. The largest remaining cascade
groups are unresolved symbols (59) and types that cannot be inferred (45). Examples
include a broken module item whose remains are read as statements, and a parameter
missing its `:`, as in `fn f(a Int)`.

Gate: a broken expression yields its syntax error only, with no follow-on type
error; `1 +` is no longer analysed as `1 + 1`; independent statements around an
error keep their types. Met on the probes; the corpus records the remaining
cascades.

## Milestone 5: liberal shapes and validation (done)

ADR 0037 records the approach: a forbidden form with one obvious reading parses to its
ordinary node and is rejected by validation, so analysis keeps reading it.

A shape joins the list only when it passes three tests, and the list cites how:

1. It has one obvious reading, which analysis uses unchanged.
2. Widening the grammar to accept it changes the parse of no input that parses today.
3. Rejecting it in the parser costs something measurable: cascading diagnostics in
   the recovery corpus, or lost structure.

Validation:

- `compose-syntax` gains `validate(root) -> Vec<ValidationDiagnostic>`, a walk over the
  tree with parent context that never mutates it. `ValidationDiagnostic` is a typed
  enum, separate from `SyntaxError`, whose variants record the spans a rule needs.
- `compose-library` renders each variant to a `SourceDiagnostic`, next to the
  `SyntaxError` conversion. Wording, labels, and fixes live there.
- `register_frontend_diagnostics` records them as errors and never as causes, so
  `is_valid()` is false while analysis continues under the obvious reading. Rules
  that need scope or types stay in resolve or types.

Shapes, in order:

1. `pub` on a block-local item, `PublicBlockItem`: "block-local items cannot be
   public", with a fix that removes `pub`. An item is block-local when it sits in a
   statement list: a function body, a block, or the top of a body snippet. Methods,
   interface members, and class fields are not block-local. Today such an item
   parses and nothing reports it; no stage enforces the rule.
2. `pub let` anywhere, `PublicLet`: "`let` bindings cannot be public; only module
   items can", with the same fix. Today `item()` reports "expected a module item",
   and the binding's value is lost to analysis. `code()` and `item()` widen so `pub
   let` reaches `let_binding`, which already accepts `pub`.
3. A named argument written with `=`, `NamedArgumentEquals`: `f(a = 1)` with a bare
   identifier before `=` parses as the `Named` argument `a: 1`, with a fix that
   replaces `=` by `:`, and the call is checked as `f(a: 1)`. Today it is an
   assignment in an expression context, and the broken argument list suppresses the
   call's arity check. `f(x.y = 1)` and `f((a = 1))` stay syntax errors.

Outside the list:

- `self` outside a method stays a syntax error, in free functions, nested functions,
  and lambdas alike, but reports "only methods can take `self`" at the `self` token
  instead of "type annotations are required here".
- `break`, `continue`, and `return` already parse anywhere a statement can, and the
  checker reports their placement from its flow context, which also types their
  result. They stay there.
- Assignment in any other expression position stays a syntax error: its reading is
  not obvious.
- `let` at module level stays "expected a module item" until the language has
  module-level values such as `static` or `const`; its reading belongs to that
  design.

Measurement: the recovery corpus gains `SHAPE_PROBES`, one per shape, which are
checked whether or not they have syntax errors. The baseline lists every diagnostic of
each shape probe, tagged as syntax, validation, or semantic. Validation diagnostics are
counted apart from follow-on diagnostics in the corpus totals. Syntax tests pin each
shape's tree and the variant `validate` returns.

What was built differs from the plan above in these points:

- A lambda body is a statement list too, so `pub` on an item inside one is reported.
- `pub let` at module level stays "expected a module item": `let` is not allowed there
  at all yet, so there is no binding to read. `PublicLet` covers every statement list.
- `PublicLet` reads "`let` bindings cannot be public", with "only module items can be
  public" as a note, and `NamedArgumentEquals` reads "named arguments use `:`, not
  `=`".
- A named argument still matches only an optional named parameter, as with `:`. The
  first probe matched a positional parameter and reported "unknown named argument",
  which `f(1, b: 2)` reports too.
- `self` outside a receiver position reads "only a method's first parameter can be
  `self`", because the same check covers `self` after a method's first parameter.
  The parameter keeps `self` as its name: making the pattern an error node left the
  body's uses of `self` unbound and added 42 cascades to the corpus.
- The playground examples, added after Milestone 4, had not been recorded in the
  recovery baseline. Recording them first raised the broken inputs from 840 to 1073,
  follow-on diagnostics to 3205, and cascades to 307, and found three panicking
  mutations of `playground/interfaces.cmps`: one on contradictory implementation
  overrides and two on a span missing from the expression table. They predate this
  milestone and remain in the baseline.

Results: each shape probe reports one validation diagnostic and the one type error its
neighbouring statement earns; before, `pub let` reported two syntax errors and four
unresolved names, and `f(1, b = 2)` an assignment error and an unresolved `b`. Over the
mutated corpus, follow-on diagnostics (3205) and cascades (307) are unchanged, and 5
validation diagnostics appear. A formatter test formats all three shapes as written.

Gate: for each shape, it parses to the ordinary node kind with no syntax error,
`validate` returns exactly its variant, its probe reports that one validation
diagnostic and only the semantic diagnostics its neighbours earn, it is analysed
under its obvious reading, and it formats. Follow-on and cascade totals in the
recovery corpus do not rise. Met.

## Milestone 6: delimiter groups (done)

Recovery sets keep a broken rule inside its group only where a rule checks them:
`Repeat`, the type rule, and two expression rules. Every other skip ignores nesting.
`if x` or `match x` without `(` skips to the next `{`, which can lie past the
enclosing `}` and inside the next item, and other skips stop at the first `}` or `|`
at any depth. A missing closer ends up wherever the next rule happens to stop, so a
function missing its `}` takes the next function in as a statement. This milestone
matches delimiters before parsing and makes each group a bound that no rule inside
it can pass. ADR 0038 records the decision and its alternatives.

- A delimiter table, built from the token stream before parsing, records where
  every `(`, `[`, and `{` group ends: at its closer, at a mistyped closer, or where
  a missing closer belongs. `<` and `>` stay out, because `<` is also comparison.
- Balanced delimiters are matched by structure alone and indentation is never
  consulted, so correct but oddly indented code parses as before. Repair applies
  only to groups that structure leaves unclosed:
  1. A closer that matches an opener further out closes it, and the groups in
     between are unclosed.
  2. An unclosed group takes the closer of a nested group of its own kind when that
     closer starts a line indented like the unclosed group's opener line and less
     than the nested opener's line. The nested group is then the unclosed one, so
     the error lands on the block whose `}` the indentation says is missing.
  3. An unclosed group ends before the first line at its own level that is indented
     no deeper than its opener's line, or where structure ended it when there is no
     such line. A function missing its `}` therefore ends before the next item. An
     unclosed `(` or `[` also ends before a `;` at its level, since no statement
     ends inside one.
  Repairs 2 and 3 leave alone a group whose contents start on a new line indented no
  deeper than its opener's line, as in an unindented function body: its layout says
  nothing about where it ends.
  4. A closer that ends no group, or one that would close a group further out, is
     the innermost group's mistyped closer when the next closer on its line would
     close the group around that one, as in `foo({ let a = 1 + ), 2)`. A stray
     closer that is the last token of an unclosed group is its mistyped closer, as
     in `if (a) { b ]` followed by `}` on the next line.
- The parser enters a group only through `p.open(..)`, which returns a `#[must_use]`
  `Group` that `p.close(group)` consumes. Inside a group the token at its end reads
  as `End`, so `Repeat`, `recover_until`, and every other skip stop there whatever
  set they were given, and lookahead (`peek`, the scanner) sees no further either.
  `close` reports tokens left in the group, then consumes the closer, reports a
  mistyped closer once, or reports the unclosed group once. A skip consumes a group
  it meets whole. `eat` refuses an opener, so no rule can enter a group without
  bounding it.
- With every rule bounded by its group, the closers leave `GROUP_KEEP` and the stop
  sets, and the unused `balanced` flag goes. Opening a group keeps only the anchors
  of the recovery set around it and closing it restores the set, which replaces
  `in_group`. A stray closer inside a group is then an unexpected token that the
  list skips.

Module probes, added to the parser corpus:

| Probe | Input | Before |
|---|---|---|
| `inner-brace-missing` | `fn f() {` / `if (x) {` / `a()` / `}` / `fn g() {}` | `fn g` inside `f` |
| `condition-without-paren` | `fn f() { if x } fn g() { 1 }` | the skip passes `f`'s `}` and `fn g` |
| `block-closed-by-paren-in-item` | `fn f() {` / `foo({ let a = 1 + ), 2);` / `}` / `fn g() {}` | 4 errors, tail at module level |
| `bracket-for-brace` | `fn f() {` / `if (a) { b ]` / `}` / `fn g() {}` | `f`'s `}` stray at module level |
| `paren-for-pipe` | `fn f() {` / `{ \|a, b) c }` / `}` / `fn g() {}` | 4 errors, stray braces |
| `function-brace-missing` | `fn f() {` / `a()` / blank / `fn g() {}` | `fn g` inside `f` |

Results: in every module probe `fn g` is its own top-level item. `f` reports one
error in each, except `condition-without-paren`, which reports the two mistakes it
contains: the condition lacks its parentheses and the `if` its braced body. Before,
the probes reported 2, 2, 4, 2, 4, and 2 errors. The `block-closed-by-paren` body
probe went from 3 errors to 1. Locality in the parser corpus rose from 98.6% to
99.4%: `boxes.cmps` and `i_heard_you_like_parens.cmps`, whose mutations used to spill
64 and 91 fragments to module level, now keep one function. Their error counts went
from 15 to 18 and from 4 to 2. In the recovery corpus, follow-on diagnostics fell
from 3135 to 2284, cascades from 272 to 203, and validation diagnostics from 5 to 0,
since no deleted closer nests a `pub fn` inside a block any more.

Gate: in every module probe `fn g` is its own top-level item and `f` reports only
the errors its input contains; the `block-closed-by-paren` body probe reports one
error; neither corpus panics, and locality does not fall. Met.

## Milestone 7: stable node identity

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

## Milestone 8: incremental reparse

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

## Milestone 9: item-pure analysis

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

## Milestone 10: recorded reads and verification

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

## Milestone 11: tooling

The LSP applies each `didChange` through `Source::edit` instead of rebuilding the
`Source`, feeds `SourceStore` revisions into verification, and republishes only
diagnostics that changed. Add id retirement and cache eviction. Add a reverse
dependents index only if measurement shows it is needed. Compare latency with the
Milestone 1 baseline.

## Parser recovery follow-ups

Broken input that no milestone yet reads well. These are recovery work, not liberal
shapes, because the input is not well-formed:

- An unterminated string runs to the end of the file; the lexer should end it at the
  line break and hand the parser a string token that carries the error (Milestone 3).
- A broken module item whose remains are read as statements, and a parameter
  missing its `:`, as in `fn f(a Int)`, are among the cascades left after
  Milestone 4.

## Dependencies between milestones

Milestones 0 through 6 run in order. Milestone 7 needs Milestone 2. Milestone 8
needs Milestones 6 and 7. Steps 1, 2, and 5 of Milestone 9 can start after
Milestone 4; steps 3 and 4 need Milestone 7. Milestone 10 needs Milestones 8 and 9.
Milestone 11 is last.

## Decisions to settle

- Which nodes are reparse boundaries beyond function bodies and blocks, and whether
  the balanced groups of the delimiter table (Milestone 6) become the boundary
  later. A repaired group's end depends on the lines after it up to the next
  dedent, so a reparse of it must include them.
- Whether a shared diagnostic type lives in `compose-syntax` or a new crate.
  Milestone 5 does not need one: validation renders into `SourceDiagnostic`.
- Granularity of `ImplIndex` and `ExtensionActivation`: package-wide hash first, a
  (type, name) index only if measurements justify it.
- Whether to build the read-recording layer in-house or adopt an existing
  framework. The LSP plan notes that compiler data may be thread-confined.
- Whether item identity needs matching against the old tree after a full reparse.

## Risks

- Milestone 7 touches every crate that reads a span; it should be split by crate.
- A missed read in Milestone 10 silently serves a stale result. The differential test
  and read-recording through private accessors are the mitigations.
- Package-wide implementation hashing invalidates many bodies on any implementation
  change until it is narrowed.
- Parser changes from Milestones 3, 6, and 7 overlap; keep them in separate commits.
- A liberal shape without a validation rule is accepted silently, as `pub` on a
  block-local item is today. Each shape lands in one commit with its rule and probe.
