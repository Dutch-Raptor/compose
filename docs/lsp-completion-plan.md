# LSP completion plan

> Historical implementation record. Runtime startup, `compose file`, REPL, and
> evaluator claims below describe the retired syntax evaluator and are superseded
> by [ADR 0028](adr/0028-retire-the-syntax-evaluator.md). The project, compiler,
> and LSP decisions remain applicable unless a later ADR replaces them.

Status: design decisions settled through Q42; implementation authorized by the user
and in progress. The full milestone is not implemented yet.

## Implementation checkpoint

- Implemented the design amendment: explicit import aliases introduce distinct
  resolved binding symbols with target links, including block and re-export
  chains. Typing/runtime consumers follow canonical targets without collapsing
  resolved binding identities. External module symbols carry source-file definition
  destinations; inline modules retain declaration origins. Resolver/checker and
  LSP protocol regressions cover these identities and navigation steps.

- Added `compose-project`: conventional target/package discovery, canonical loading
  boundaries, nested-package rejection, declared inline/external module graphs,
  explicit source revisions, disk snapshots, overlays, and lookup dependencies
  (including missing-file alternatives).
- CLI disk loading now uses the shared source service and package boundary. LSP
  open/change/close notifications feed the same overlay service for file URIs;
  virtual documents retain their independent identities.
- Added `mod`/`pub mod` and explicit/grouped/aliased `use`/`pub use` syntax/ASTs,
  including localized unfinished-import recovery. The graph rejects executable
  module-level statements/expressions and block-local `mod` declarations.
- Added project, parser, URI, overlay-lifecycle, and Windows junction-boundary tests.
- Added the compiler-owned declaration index and `check_program` API. Module-level
  imports/re-exports preserve declaration identity; the resolver handles qualified
  value/type paths and hoisted block imports. Program checking covers all declared
  sources, validates root `main`, treats omitted named-function results as Unit in
  program mode, gives module-qualified nominal identities, and checks item/member
  privacy plus defining-module inherent ownership and package-wide interface
  coherence. Program regression tests cover these cases without executing I/O.
- Added `eval_program`: checking gates startup, static declarations are linked by
  checked identity, and root `main` is invoked after types/functions/interface
  witnesses are available. Runtime tests cover cross-module recursion, hoisted
  imports, aliases/re-exports, `Self`, descendant-private members, lambda snapshots,
  interface dispatch, invalid unused modules, and cross-module panic traces.
- Normal CLI `file`, `check`, and `infer` now use the declared program tree. Added
  a runnable `examples/modules` package and migrated the output-callables example
  and CLI fixtures. The README describes the new startup semantics.
- Still pending: migration of the remaining legacy examples, extension support,
  persistent semantic queries/recovery, project-aware editor analysis and scheduling,
  completion, guarded auto-import acceptance, and chains. LSP roots/configuration,
  graph caches, and watcher-driven dependent analysis also remain to be wired up.
- Compiler linking/program checking and checked runtime startup are available as
  library APIs and wired into normal CLI execution/checking. Persistent query
  metadata and editor semantic integration are not connected yet. Standalone
  named-function annotation behavior has not yet
  been migrated to the final universal omitted-Unit rule.
- Explicit standalone file checking/evaluation still reject module/import trees;
  use the program APIs for those. Top-level scripts remain supported through REPL
  and embedding evaluation, not normal CLI `file`/`check`/`infer` commands.
- Adopted the user's Group/Path/Leaf import-tree representation with optional
  incomplete-syntax accessors, progress guarantees, delimiter/item-boundary
  recovery, and local malformed-leaf rejection. Added regression tests covering
  missing names/aliases/commas, invalid tokens, later declarations, and depth limits.
  Integrated `cargo test --workspace --no-fail-fast`, formatting, and whitespace
  checks now pass in the working tree, including runtime/CLI program tests.

## Outcome and scope

Deliver semantic completion for Compose applications, examples, and configured
direct-file entry points. This is a compiler/project milestone followed by an LSP
feature, not a protocol-only change: module imports and extension activation are
not statically supported today. The compiler owns discovery, visibility, coherent
implementation selection, scope rules, and member applicability; the LSP owns
document versions, scheduling, protocol presentation, and acceptance edits.

## Settled product decisions

- Complete visible names, context-appropriate keywords and types, receiver members
  after `.`, qualified members after `::`, and optional named arguments.
- Defer class-field initializer completion and generated implementation stubs.
- Insert names rather than call snippets or automatic parentheses; replace the
  identifier being edited. Named arguments insert `name: `.
- Include candidates requiring an import, including extension members requiring
  activation. Workspace discovery and prerequisite semantic support are in scope
  for the plan, rather than silently deferred.
- Implement the language prerequisites before semantically valid auto-import
  completion: static modules/imports and extension declarations/activation.
- Adopt a Rust-inspired declared module system with conventional executable
  targets: `main.cmps`, `examples/name.cmps`, and
  `examples/name/main.cmps`. Each executable has its own module root and uses
  `fn main()` for startup. Top-level statements and expressions are forbidden.
  This supersedes the earlier decision to defer startup-function requirements.
- Every module top level, including entry files, child files, and inline module
  bodies, contains items only: classes, functions, implementations, interfaces,
  other type declarations, static items, and module/import declarations. Executable
  statements and expressions belong inside functions/methods (including closures),
  not directly in module bodies. Static items are declarations, not an exception
  allowing load-time execution; this milestone does not introduce new static
  initializer evaluation rules. Explicit REPL/embedding evaluation remains separate.
- Support inline `mod name { ... }`, `name.cmps`, and `name/mod.cmps` module
  definitions. Diagnose competing file definitions. Only explicitly declared
  modules enter the module tree; auto-import discovery follows that tree rather
  than scanning arbitrary source files. External packages and custom module-path
  attributes are deferred.
- Omitted named-function return annotations mean Unit, not inferred return types.
- Recover known scopes and receiver types through incomplete syntax and unrelated
  errors. Do not offer speculative receiver-member lists for genuinely unknown
  receiver types.
- Use `root::`, `self::`, and `super::` paths. `root` names the selected entry
  module, without introducing crate/package terminology.
- A `mod` declaration discovers declarations and does not execute child-module
  code. The accepted `main` target model supersedes the earlier recommendation
  of executable top-level statements in entry modules. REPL and explicit embedding
  evaluation remain separate capabilities.
- Ordinary `use` bindings are block-scoped and hoisted. Module-level `pub use`
  supports re-exports; block-local `pub use` is rejected. Extension activation
  remains logical-module-scoped initially.
- Accepting an unavailable candidate adds the necessary import/activation edits,
  visibly advertises those edits, and reuses existing imports and aliases without
  duplication. Only the selected extension member is activated; conflicting
  activations are not offered automatically.
- A minimal `compose.toml` marks the package directory and discovery boundary.
  Initial target discovery follows the accepted conventional application/example
  layouts; package metadata and dependency declarations remain deferred.
- A source file cannot belong to two packages. Package directories may not
  contain other packages. Module loading outside the package directory is
  forbidden; cross-package imports require a later dependency feature.
- Shared-library targets are deferred initially. Preserve the future option of
  a `lib.cmps` target, either without `main.cmps` or alongside it in one package.
  Library naming, namespaces, dependencies, and sharing semantics are not yet
  accepted.
- Do not forbid one physical module file from appearing in multiple executable
  target trees. Check each application, example, or direct-file invocation from
  its entry point; validity is determined in that context, not by a global
  unique-target-membership restriction.
- Explicit direct-file invocations remain supported, including their declared
  modules. Editor support may be reduced when an invocation root is not known.
- LSP configuration can supply additional entry points to check, supplementing
  conventionally discovered application/example roots. It is not a required
  editor-only setting for conventional projects.
- For a direct-file invocation without a manifest, the entry file's directory is
  the module-loading boundary. Inside a package, retain the package boundary;
  selecting another entry point changes the module-tree root, not package ownership.
- Multiple-entry-point editor ambiguity may degrade completion. Do not introduce
  a multi-context checker model or require an active-target picker for this case.
  The LSP adapter may merge identical suggestions and suppress conflicting
  candidates; independently invoke ordinary checking from each enabled entry point.
- Extension completion activates only the selected member through a qualified
  `use extension` path, merging existing selective directives where possible.
  No ordinary extension-name import is needed unless the name is referenced.
  Do not automatically activate a member if activation introduces a lookup conflict.
- Expected types rank suggestions rather than hard-filtering ordinary accessible
  names. Member suggestions must still satisfy access and receiver requirements.
- Include type-directed expression chains when feasible, such as `text.len()`
  for an expected Int. Increasing chain complexity lowers ranking; depth and
  work budgets bound search as specified below. Chains are an explicit exception
  to name-only insertion.
- On auto-import name collisions, reuse a usable existing alias; otherwise insert
  the qualified path. Never invent aliases or redirect existing name bindings.
- Ordinary auto-imports go at the top of the file by default, preserving comments
  and import groups. Narrow/block-local import placement is a deliberate user
  choice, not the completion default.
- Explicit extension activation is logical-module-scoped, not physical-file-scoped.
  It applies in the module's ordinary blocks, not automatically in child modules;
  inline and file-backed modules behave alike. Block-local activation is deferred.
- Generated chains start from visible values and follow accessible fields or
  methods callable without supplied arguments. Do not synthesize arguments,
  conversions, or arbitrary free-function calls to obtain a starting value.
- Bound chain search to two member steps, 256 candidate expansions, ten chain
  suggestions, and an additional ten-millisecond search deadline. Use cached
  member metadata and avoid revisiting equivalent states; benchmark these initial
  limits. Ordinary completions remain available if chain search exhausts its budget.
- Chains use already-available members only; they do not add imports/activations.
  Direct member completion still offers inactive extensions with selective edits.
- Completion does not execute code or introduce purity inference. Show full chain
  expressions and result types; zero-argument methods may still have effects.
  Exclude Never-result steps from chain generation.
- Improve shared syntax/resolution/checking recovery rather than inventing
  completion-only rewritten-source snapshots. Preserve recoverable statements,
  scopes, and types around malformed nodes; invalid programs still fail checking.
- Normal CLI application/example execution uses `main`, and `mod`/`use` replaces
  legacy file-path imports. Compatibility may break freely at this stage: do not
  add migration diagnostics. Keep explicit expression/statement evaluation for
  REPL and embedding APIs as a separate capability.
- `mod` declarations are allowed only at module level, including inline modules,
  not function bodies or arbitrary expression blocks. This is a lasting language
  rule rather than an initial implementation restriction.
- Completion presents signatures/result types, provider paths, edit requirements,
  and existing source documentation. Narrative native-library documentation
  metadata is deferred; native checked signatures are included.
- Auto-imports go at the top of the containing logical module, never automatically
  into a function block. For file-backed modules this is the file top; inline
  modules receive imports at their own header. Preserve documentation/comments.
- Prefer exact/prefix text matches with lightweight fuzzy matching as a fallback.
  Within comparable text matches favor expected-type fit, fewer edit requirements,
  shorter chains, and nearer bindings; ties have deterministic order. Keep
  accessible ordinary names even when their types do not match the expectation.
- Support identifier completion, member/path triggers after `.` and `::`, and
  manual completion in appropriate contexts. Suppress code candidates in comment
  and string contents. Types, import paths, and named arguments have context-specific
  candidate sets.
- Open buffers override disk sources, including imported modules. Cache analysis
  and indexes by source versions, invalidate affected dependents, cancel superseded
  work, and do not apply import edits computed against obsolete document snapshots.
  Completion requests should not rebuild the whole package.
- Ordinary `use` supports explicit paths, aliases, and grouped/nested imports.
  Wildcard imports are deferred; completion always generates explicit imports.
- Adopt module privacy with private and `pub`, deferring restricted visibility
  forms. Private declarations, fields, methods, and extensions are accessible
  within their defining module and descendants. Public access requires an
  accessible path or valid re-export. Re-exporting through a private module is
  allowed for a public declaration; `pub use` cannot widen a private declaration.
- Discover the module tree and collect declarations before checking bodies.
  Explicit `as` aliases introduce distinct resolved symbols, with their declaration
  origin at the alias binding in the `use` statement and a target link to the
  imported symbol. Uses of the alias resolve to that alias symbol; the source path
  in the import resolves to its target, not to the alias being declared. Thus
  `use counter::Counter as Count;` gives definition navigation from a use of
  `Count` to this import, and from `Counter` in the import to its declaration.
  This is resolver-owned identity, not an LSP navigation special case. Alias
  chains retain each binding's symbol while semantic operations follow target
  links to the canonical declaration: aliases never create new nominal types,
  callable signatures, implementation ownership, or runtime declarations.
  External module symbols carry their resolved module source as their definition
  location: go-to-definition on a module name opens the actual selected file
  (`<module>.cmps` or `<module>/mod.cmps`), at its start, rather than stopping at
  the `mod` declaration in the parent. This applies to resolved module names in
  declarations, imports, and qualified paths. Inline module definitions remain
  at their declaration in the containing file. Explicit aliases of module symbols
  retain the alias-binding navigation rule above; their import source path leads
  to the module file. Definition locations come from resolver/project metadata,
  not LSP filename guessing. Missing or competing module files must not produce
  an invented destination.
  Mutually referring modules/declarations are allowed. Diagnose alias/re-export
  cycles that cannot reach a declaration; modules have no load-time execution.
- Package ownership is the interface coherence unit: an implementation is legal
  if the package owns the interface or target type. Inherent implementations
  remain restricted to the class's defining module.
- An executable has exactly one root-level, non-generic `main` with no parameters
  and result Unit or Never. Omitted result annotations mean Unit. A child module's
  `main` is an ordinary function. The complete declared module tree must check
  successfully before startup execution.
- Completion exposes checked native exports/members and valid source declarations,
  not runtime-only library items without checked signatures. Preserve ordinary
  builtin shadowing; do not add a new standard-library namespace in this milestone.

## Current implementation evidence

- `compose-lsp/src/lib.rs` has no completion capability or request handler.
- `compose-lsp/src/analysis.rs` caches source and checking results per open
  document; documents are independent and imports are not loaded by its world.
- UTF-16 position conversion and an in-memory protocol test harness already exist.
- Checked signatures, expression/binding types, symbol identities, and source
  documentation are available. Native documentation metadata needs separate work.
- Resolver scope enumeration at a cursor and a persistent member-candidate query
  are missing. The checker retains selected members, not a public candidate index.
- Malformed statements cause resolution/checking to skip their containing body,
  so ordinary partial checking alone cannot support common unfinished expressions.
- Existing file imports execute imported files at runtime, but static resolution
  ignores them and static checking does not support them. Named extensions and
  activation directives are documented but not implemented.

## Module reference

Rust explicitly declares modules with `mod`, supports inline definitions and
`name.rs`/`name/mod.rs` file layouts, and uses `use` for name bindings. These are
reference rules, not yet all accepted Compose decisions:
https://doc.rust-lang.org/book/ch07-02-defining-modules-to-control-scope-and-privacy.html

Cargo's transferable idea is separate executable targets with their own module
roots, including single-file and multi-file examples. Cargo itself uses a manifest
plus layout conventions; a `main` function alone does not identify a project.
References:

- https://doc.rust-lang.org/cargo/guide/project-layout.html
- https://doc.rust-lang.org/cargo/reference/cargo-targets.html
- https://doc.rust-lang.org/cargo/commands/cargo-locate-project.html

Accepted: conventional `main.cmps` program roots, `examples/name.cmps`
single-file example roots, and `examples/name/main.cmps` multi-file example roots.
Executables share the `fn main()` startup rule; module declarations remain
independent of startup. `compose.toml` provides package boundaries; explicit
direct-file invocations and low-level REPL/embedding evaluation remain supported.

## Implementation sequence

Each phase should land with tests at its compiler or protocol boundary. Preserve
unrelated working-tree changes and existing inference/capture/default semantics.
Do not build a completion-specific approximation of the language.

### 1. Shared source service, package discovery, and module graphs

- Extract reusable source/project loading from binary-specific worlds. It must
  serve CLI checking/execution and editor analysis without executing source code.
- Treat `compose.toml` as the initial package marker; no dependency or library
  manifest schema is required yet. Discover the default application and conventional
  example roots within that boundary; supplement them with configured LSP roots.
- Keep explicit direct-file invocations. Without a manifest their parent directory
  is the loading boundary; within a package its existing boundary applies.
- Build a declared module graph for each invocation, including inline modules and
  Rust-style external-module file/directory resolution. Diagnose missing modules,
  competing file forms, nested packages, and boundary escapes. Check canonical
  filesystem paths, including symlink/junction escapes, rather than only string
  prefixes. Module paths and source identity must be explicit.
- A physical file may occur in multiple invocation graphs. Do not reject it and
  do not add a multi-context inference solver. Each invocation is checked normally;
  optional aggregation is an LSP responsibility.
- Support disk sources plus open-buffer overlays, source revisions, module/import
  dependency edges, and invalidation of missing-file lookup results when files
  are created. Keep this service independent of LSP types.

Gate: CLI and editor discovery agree on roots/module files, importing sources
performs no I/O effects from Compose code, and boundary tests pass on Windows.

### 2. Module/import syntax, declaration linking, and ownership

- Add module-level-only `mod`, inline modules, `use` trees, aliases, grouped/nested
  imports, `pub mod`, and `pub use`. Add `root`, `self`, and `super` path handling.
  Remove legacy file-path import syntax/semantics without migration diagnostics.
- Enforce item-only module bodies in program checking. Diagnose top-level local
  bindings, assignments, calls, control-flow statements, and bare expressions in
  entry, child, and inline modules. Recovery may retain malformed nodes for editor
  queries but must not make these programs valid. Keep executable function/method
  bodies and explicit REPL/embedding evaluation supported.
- Make omitted named-function results Unit while retaining explicit `!`. Do not
  change lambda result inference or portable missing-parameter-type diagnostics.
- Collect module/item declarations before resolving imports and bodies. Resolve
  explicit aliases to distinct binding symbols with target links, preserving
  canonical declaration identity for typing and runtime linking. Re-exports must
  retain explicit alias bindings rather than collapse their symbol identity;
  detect unresolved alias cycles with source diagnostics. Mutually recursive
  functions/classes/modules must remain legal.
- Apply existing namespace/shadowing rules to imports and items. Reject ambiguous
  conflicting import bindings rather than choosing by declaration order; ordinary
  sequential locals retain their established shadowing behavior.
- Implement public/private module access and descendant access for private fields
  and methods. Check every path segment or an accessible re-export route. Re-export
  visibility cannot exceed the underlying declaration's visibility.
- Carry logical home-module and package ownership through portable declarations.
  Package ownership governs interface orphan/overlap checks; the exact defining
  module governs inherent implementation ownership.

Gate: importing a declaration preserves its nominal/signature identity; explicit
aliases have distinct resolved symbols and source origins with navigable target
links (including block imports and alias/re-export chains); aliases
and visibility work across files, legal recursion checks, invalid cycles fail,
and top-level statements/expressions are rejected in all module forms while the
same executable constructs remain legal inside appropriate function/method bodies.

### 3. Checked program startup and runtime module linking

- Add a program-checking orchestration layer over independent declaration/body
  checking, validating `main` and every declared source module before execution.
- Hoist/link runtime classes, functions, interfaces, witnesses, and module aliases
  before calling `main`. Respect checked cross-module identities and member
  selections; module loading itself must not evaluate top-level code.
- Preserve source spans across modules for panic/error traces. Runtime access must
  agree with checker privacy, including private parent members accessed by children.
- Update normal CLI execution/check commands and runnable examples to program
  semantics. Keep explicit REPL/embedding expression/statement evaluation separate;
  do not implicitly wrap programs in synthetic `main` functions.

Gate: a multi-file example executes, malformed/ill-typed unused declared modules
prevent startup, and a panic retains its cross-module source trace.

### 4. Extensions and shared member applicability

- Implement the accepted extension model in
  [the class/extension design](user-defined-types-design.md) and
  [ADR 0009](adr/0009-lexical-items-and-file-scoped-extension-activation.md), with
  logical-module explicit activation replacing its original physical-file wording.
- Support public/private named extensions, receiver and associated functions,
  qualified access without activation, defining-scope implicit activation,
  selective explicit activation, and concrete target filters for generic extensions.
- Represent activation with explicit scope identities. Explicit `use extension`
  is allowed at module level only for now; local extension declarations retain
  their accepted implicit lexical activation. Child modules do not inherit explicit
  parent activation merely by residing in the same physical file.
- Enforce non-overloaded callable lookup/coherence rules and inherent-member priority.
  Under [ADR 0032](adr/0032-core-iterator-extensions-activate-by-default.md), allow
  provider coexistence, give default and explicit activation equal priority, and
  diagnose ambiguous interface/extension lookup at the use site. Selective directive
  validation remains atomic; ordinary member collisions do not invalidate activation.
- Expose a compiler-owned member query supporting ordinary lookup, generic receiver
  substitution, generic-bound evidence, current activation, and potential providers
  requiring imports/activation. Unproven obligations must not be treated as proven
  merely because a speculative query could bind an unknown inference variable.

Gate: checker, runtime dispatch, and candidate enumeration agree on accessibility
and applicability; rejected activation never silently changes another call.

### 5. Shared recovery and persistent semantic query output

- Replace all-or-nothing malformed-body skipping with shared localized recovery.
  Recover valid statements/declarations around error nodes; carry Unknown/error
  dependencies rather than asserting that broken syntax is valid. Missing member
  identifiers must not use detached placeholder identities as actual source names.
- Retain declaration-first checking and body inference behavior from existing ADRs.
  Preserve receiver information for `value.`, `value::`, and unfinished argument
  lists, without LSP-only source rewriting or program execution.
- Expose cursor-to-scope and visible-symbol enumeration, including builtin globals,
  nested scopes, lexical/flow scopes, sequential locals, hoisted items/imports,
  generic binders, and private visibility. Respect named-function capture restrictions,
  lambda snapshots, and defaults' surrounding-scope/no-parameter rule.
- Retain candidate member/field/implementation metadata currently discarded after
  checking. Expose expected types, instantiated signatures, and optional-named
  argument candidates through compiler-owned, read-only queries.
- Preserve known receiver/member information despite unrelated errors. For a truly
  unknown receiver, return no speculative member set. Use isolated compatibility
  checks for ranking; queries cannot mutate shared inference state.

Gate: completion queries work in normal unfinished code, while existing valid-file
inference and invalid-file diagnostic recovery tests continue to pass.

### 6. Versioned workspace analysis and basic LSP completion

- Add completion capabilities and request handling in `compose-lsp/src/lib.rs`;
  keep protocol/item/edit formatting out of the compiler. Reuse tested UTF-16 and
  CRLF position conversion and the existing in-memory protocol harness.
- Add project-aware worlds and source-version caches in the analysis layer. Open
  buffers override disk. Invalidate changed declarations and dependents without
  rebuilding everything per completion request. Observe source/manifest/module-file
  changes, including new/deleted modules and closing an overlay back to disk.
- Keep transport responsive while analysis runs: coalesce/cancel superseded work,
  validate query revisions, and prioritize current-buffer completion. Compiler
  state need not become multi-context or globally shared mutable solver state.
- For files present in several invocation graphs, merge identical completion edit
  plans and suppress conflicting candidates. This degraded case must not require
  a target picker or richer checker semantics.
- Implement names, contextual keywords/types, fields/receiver methods, qualified
  paths, import paths, and optional named labels. Suppress already-supplied labels;
  unknown callees cannot yield invented named-argument suggestions. Never offer
  associated functions as receiver methods or runtime-only native exports.
- Trigger identifier completion normally and use `.`/`:` triggers with syntax
  context distinguishing `::` from a single colon. Handle manual invocation and
  incomplete-list retriggers; suppress code items in comments/string contents.
- Ordinary items replace the edited identifier with a name; named labels insert
  `name: `. Preserve existing suffixes/punctuation. Show signatures/types, source
  docs, provider paths, and edit requirements; negotiate optional client presentation
  features rather than require snippets.
- Match/rank using the accepted text/type/edit-cost/complexity/locality policy,
  with deterministic semantic deduplication and tie ordering. Do not hide an
  ordinary visible name solely because its type differs from the expectation.

Gate: unsaved edits and dependency changes update completion, Unicode edit ranges
are correct, cancellation does not produce stale responses, and base requests do
not redo full-project analysis.

### 7. Auto-import and selective activation edits

- Index accessible declarations/re-export routes from declared modules, not arbitrary
  undeclared `.cmps` files. Reuse existing imports/aliases. Otherwise generate an
  explicit `use` at the containing module header; preserve leading documentation,
  comments, newline style, and existing import groups.
- If a short name would capture/redirect another binding, use an existing usable
  alias or the qualified path. Do not invent aliases, rename declarations, or add
  wildcard imports.
- Member candidates may require importing an interface or selectively activating
  an extension. Generate qualified `use extension ...::{member}` and merge selective
  directives rather than enabling unrelated members. Add concrete-target filters
  where needed. Validate the complete activation change against module/block
  conflicts before offering it.
- Bind item data/edit plans to document and dependency revisions. Revalidate on
  resolution/acceptance and reject obsolete plans; do not silently switch providers.
  Import/activation edits must be non-overlapping with the identifier replacement.

Protocol safety gate: LSP completion `additionalTextEdits` are ordinary unversioned
text edits, while a workspace `TextDocumentEdit` can address a particular document
version. Do not claim that a version stored in item data makes client-applied edits
version-safe. Prototype guarded acceptance using versioned workspace edits and an
acceptance command, verifying client ordering and UX in the supported editor. If
needed, use a no-op primary completion edit and atomically apply the actual
replacement plus imports in the guarded command. Negotiate capabilities; where a
client cannot support safe auxiliary edits, degrade to qualified-name completion
or omit activation-requiring items. If this cannot preserve the agreed safety and
acceptance behavior, report the limitation before implementing an unsafe fallback.

Primary protocol references:

- [Completion item edits/commands](https://github.com/microsoft/language-server-protocol/blob/gh-pages/_specifications/lsp/3.17/language/completion.md)
- [Versioned workspace edits](https://github.com/microsoft/language-server-protocol/blob/gh-pages/_specifications/lsp/3.17/types/workspaceEdit.md)

Gate: accepting an item yields a correctly resolved symbol/method without duplicates,
name capture, activation conflicts, or stale auxiliary edits. Applying all planned
edits to a current test snapshot must resolve to the advertised declaration.

### 8. Bounded type-directed chains

- Enable only in value-expression contexts with a useful known expected type.
  Start at visible values matching the textual query. Traverse fields and methods
  callable without supplied arguments whose instantiated results are known.
- Use already-available members only; no guessed arguments/conversions/free-function
  starting calls, import/activation planning, Unknown-result expansion, or Never steps.
  Allow ordinary omitted optional/default/variadic parameters according to the
  shared callable matcher; zero supplied arguments does not imply purity.
- Use deterministic breadth-first typed-edge exploration and a bounded frontier.
  Preserve different starting bindings/member paths and instantiated generic arguments.
  Candidate checking must be isolated from original inference and other candidates.
- Enforce two member steps, 256 examined typed-edge candidates, the best ten chain
  results, and the ten-millisecond stop-work deadline. Count rejected edges toward
  the work limit; inspect cancellation before expensive applicability operations.
- Prefer shorter/less complex chains under otherwise comparable relevance. Display
  the full expression/result type and insert real parentheses for actual calls.
  Do not append duplicate selectors/calls to an existing expression suffix.
- Base completion is independent of the chain budget. Mark results incomplete
  when exploration truncates, where appropriate for client retrigger behavior.

Gate: `text.len()` and `record.name.len()` are offered for Int expectations; deep,
wide, recursive, generic, and cancelled searches stay within deterministic work
bounds and cannot execute code or change typing state.

## Acceptance and verification matrix

1. Package/target discovery: main, single-file/multi-file examples, configured
   direct roots, no-manifest directory boundaries, both external module file forms,
   inline modules, missing/competing definitions, nested packages, and canonical
   boundary escapes. Sharing a source between targets is allowed.
2. Language linking: explicit/grouped/aliased imports, hoisting, `root/self/super`,
   public re-exports through private paths, descendant-private fields/methods,
   inaccessible siblings, legal mutual recursion, unresolved alias cycles, and
   package-level interface coherence versus exact home-module inherent ownership.
   Assert distinct alias symbol identities and origins, import-path resolution to
   the target, and target-link traversal through block imports and re-export chains.
   Protocol coverage must verify `Count` use -> alias import and `Counter` in that
   import -> original declaration, with no alias-specific LSP branching. Typing
   and runtime tests must continue to prove aliases preserve nominal/callable identity.
   Verify module navigation for both external file layouts, module declarations
   and qualified/import paths, inline modules, aliased modules, and missing or
   competing files. External module destinations must match graph-selected sources.
   Reject top-level statements/expressions in entry, child, and inline modules;
   accept item declarations there and executable code inside function/method bodies.
3. Startup/runtime: omitted Unit results, explicit Never main, bad/missing/duplicate
   or parameterized/generic main, no module-load effects, checking unused declared
   modules, cross-module captures of static items, witness dispatch, and error traces.
4. Extensions: qualified/implicit/full/selective/generic-targeted activation,
   aliases, public/private access, receiver versus associated lookup, conflicts,
   inline versus file-backed module scope, and rejection of explicit block-local use.
5. Queries/recovery: shadowing, before/after sequential declarations, nested lexical
   and flow bindings, captures/default scopes, incomplete selectors/calls/types,
   unrelated parse/type errors, known generic bounds, and genuinely unknown receivers.
6. Completion protocol: advertised capabilities, identifier/dot/path/manual triggers,
   comments/strings, type and named-label contexts, signatures/docs, stable ranking,
   identifier-middle replacements, existing punctuation, Unicode/CRLF, unknown URIs,
   full/incremental edits, stale versions, and unsupported client capabilities.
7. Workspace/edit behavior: imported unsaved buffers, declaration/body/dependency
   changes, module creation/deletion, closing overlays, cancellation, shared-file
   ambiguity degradation, alias reuse, qualified collision fallback, no duplicate
   imports, selective activation, preserved comments, and stale acceptance rejection.
8. Chains/performance: depth 0/1/2 and rejected depth 3, work/result caps, distinct
   same-type paths, cycle/wide-frontier cases, generic substitutions, optional/default
   zero-argument calls, Unknown/Never results, inaccessible/inactive members, no
   argument synthesis, no execution/purity assumptions, and deterministic fake-clock
   deadline/cancellation tests. Measure real latency separately on small and large
   fixture packages; record baseline/request timings and cache/invalidation counters.

Run targeted crate tests per phase, then `cargo test --workspace --no-fail-fast`,
format checking, and whitespace checks. Add runnable package/example fixtures and
protocol tests that apply accepted edits and recheck the resulting program.
Validate the supported editor's completion and guarded-acceptance UX, not only a
mock client. Do not infer universal timing guarantees from a single benchmark.

## Deferred work and explicit non-goals

- Cross-package dependencies/imports, package naming/metadata/registry design,
  shared `lib.cmps` targets, and packages containing both library/application targets.
- Wildcard imports, restricted `pub(...)`, custom module-path attributes,
  class-field initializer completion, generated implementation stubs, ordinary
  argument snippets/automatic parentheses, and native narrative-doc metadata.
- Unimported/inactive-member chains, guessed call arguments, conversion chains,
  arbitrary starting free-function calls, and a new purity system.
- New multi-context checker semantics, mandatory target-selection UI, source files
  exclusively owned by one target, nested packages, and upward cross-boundary imports.
- Legacy import migration diagnostics and compatibility for old CLI top-level scripts.

Shared recovery/query output and scoped activation must remain reusable so deferred
features do not require an LSP-only language fork or a future ownership rewrite.

## Main implementation risks

- The prerequisite module/extension work is larger than protocol plumbing. Keep
  declaration linking and semantic query APIs as explicit testable seams.
- Recovery must not manufacture valid types from malformed nodes or erase unrelated
  earlier accepted constraints. Preserve existing provenance/recovery regression tests.
- Import/activation changes affect names beyond the cursor. Validate semantics and
  versioned acceptance, especially in inline modules and unsaved dependencies.
- Compiler data may be thread-confined. Keep scheduling/transport boundaries explicit
  rather than casually making shared solver state concurrent.
- Performance depends on cache/invalidation quality as well as chain limits. The
  ten-millisecond exploration budget alone does not make whole-workspace analysis fast.

The plan must use Compose's own visibility, capture, generic-bound, member lookup,
and extension activation rules rather than inventing an LSP-only language model.

## Chain-search implementation prior art

See [gopls research](gopls-chain-completion-research.md), which distinguishes
current documented behavior from historical source evidence. Keep the accepted
Compose limits rather than copying gopls settings. Use deterministic bounded
breadth-first exploration, preserve distinct receiver paths, keep the best ten
results rather than the first ten, and isolate speculative compatibility checks
so one candidate cannot change another's inference. Check cancellation/deadline
per expansion and cap queued work. The deadline is a stop-work goal for chain
exploration, not a promise that an entire LSP response always takes ten milliseconds.

## Follow-up: block-local extension activation

Equalize extension activation with ordinary block-local imports in a later
milestone. The initial implementation must represent activation with an explicit
scope, rather than bake file-wide activation into candidate discovery and dispatch.
Initially only logical-module-level explicit activation is legal; keep the scope
representation capable of supporting block-local activation later. This avoids
an architectural rewrite when the language removes the current asymmetry.
