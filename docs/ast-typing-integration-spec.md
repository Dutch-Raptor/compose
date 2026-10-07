# AST typing and CLI integration

The subsequent [type system expansion](type-system-expansion-plan.md) replaces
the special builtin signature seam with library metadata from `World`, and adds
strings, Vec literals, and Unit-returning while/Vec-for loops. The decisions below
record the initial milestone; its unsupported-feature list is historical.

Status: implemented and covered by source/CLI integration tests. The implementation branch is
`codex/ast-type-checking`, based on `features/static-typing`, with the completed
solver saved as a baseline. Q1–Q8 are settled.

## Requested outcome

Read a source file, parse it, resolve names, type-check its supported constructs,
and emit source diagnostics. Connect the existing body inference engine to the
real syntax tree while preserving the semantics in
[the typing specification](static-typing-spec.md).

## Settled constraints inherited from the type system

- Parameters and return types are declared, including explicit `-> ()`.
- Function bodies check independently against available declarations. Collect
  signatures before checking calls; caller inference cannot specialize a generic
  function's definition.
- Generate requirements in semantic source order, with operands checked before
  their containing operation. Return checks have ordinary precedence.
- Preserve semicolon discard, implicit Unit alternatives, and no-normal-value
  completion. Branch joining is ordinary equality with branch provenance.
- Use the name resolver's SymbolId and ExprId. Name and member discovery belong
  outside the equality solver.
- Preserve partial information and originating error causes. Avoid duplicate
  diagnostics and errors caused solely by already unavailable information.
- Keep structured results and partial type tables available independently of CLI
  formatting. Typed IR lowering is a later consumer.

## Repository facts recorded before implementation

- `Source::new` parses immediately. Parse errors are represented on the syntax
  tree; warnings are available separately.
- `ExprIdTable` assigns expression IDs to syntax nodes by span. Resolver results
  include declaration and usage mappings to symbol IDs. Declaration identifiers
  supply the identity; whole function spans do not stand in for their names.
- Named function parameter annotations are already required by parsing. Return
  annotations are optional in the current grammar and need static validation.
- The type parser currently panics on `(` and cannot represent `Fn(...) -> R`.
  Supporting the agreed type surface therefore includes parser/AST work for Unit
  and function types, with diagnostics for malformed annotations instead of panic.
- Generic binder syntax currently reuses type-argument parsing. It can represent
  nested forms such as `fn f<Foo<T>>`; these are not part of the agreed generic
  system and need validation.
- Typed block statement iterators omit semicolon tokens. Untyped syntax retains
  them. Add AST accessors for discard and final-expression semantics rather than
  inspecting source text in the type checker.
- Resolver traversal predeclares functions and resolves their bodies before
  sibling statements. This traversal order is not constraint precedence.
- `Vec` is absent from the runtime library's globals. Path and field resolution
  visit the receiver but do not give `new` or `push` a callable symbol identity.
- `NameResolver::set_emit_diagnostics(false)` suppresses printing. Unresolved
  symbols are returned separately from sink errors and need presentation through
  the shared diagnostic collector.
- Current signatures reject Unknown. Body-owned diagnostic IDs cannot be moved
  to another body. Partial erroneous declarations require a deliberate bridge.
- Existing `infer` and `file` commands reference the removed inference engine.
  Both references must be resolved to compile the CLI. File execution remains
  separate from the small static-checking subset in this milestone.
- Imports are currently ignored by name resolution. Multi-file import checking
  cannot be assumed to work merely because the CLI reads an entry file.
- Missing parameter annotations already emit parser errors, while an omitted
  return annotation does not. A global stop-on-parse-error rule would prevent
  the accepted partial-signature recovery.
- Missing required AST children can currently become detached placeholder nodes,
  including Unit for a missing expression. Resolver ID lookup assumes real nodes.
  Checked accessors and parser hardening are necessary for reliable recovery.
- Runtime mutability already prevents assignment and mutating methods through
  initialized immutable bindings; call results are mutable temporaries. AST
  validation should preserve these rules separately from type equality, without
  introducing borrow checking. Uninitialized bindings have separate rules.

## Accepted integration decisions

### Q1: CLI command and execution behavior â€” accepted

Add `compose check <file>` for static diagnostics and route
`infer` through the same pipeline for type-table inspection. Keep runtime
execution separate from the initial small typing subset.

### Q2: Built-in vector surface â€” accepted

Support `Vec<T>`, `Vec::new()`, and `v.push(value)` through a small
explicit builtin resolution/signature seam. General method/extension discovery
remains deferred.
Existing runtime Array behavior must not silently define Vec semantics.

### Q3: Invalid declaration recovery â€” accepted

Preserve valid parts of signatures with invalid or missing
annotations, and propagate the declaration's original error to dependent bodies.
This needs declared types and portable error causes, with an explicit import into
body inference. Unavailable annotation parts remain holes, while known parameter,
result, and surrounding structural information remains usable. Dependent uses
must not repeat the originating annotation diagnostic. This follows the existing
recovery principles.

See [ADR 0003](adr/0003-preserve-partial-signatures-across-body-checks.md).

## Additional accepted decisions

### Q4: Top-level statements â€” pending

check executable top-level statements together as a module body,
with no expected final-value type. Top-level `return` is invalid.

### Q5: Nested named functions â€” pending

support independent nested named functions, with their own
generic parameters and without capturing enclosing locals or generic parameters.
Reject unsupported captures explicitly rather than sharing body inference state.

### Q6: Initial source coverage â€” pending

support the agreed core plus simple fixed-signature Int arithmetic and Bool logic. Imports, strings, array literals, loops, lambdas,
destructuring, named/default arguments, and overloaded operators such as equality
produce explicit unsupported-feature diagnostics; independent code still checks.
This is a milestone limit, not a permanent change to the language's runtime.

### Q7: Structurally malformed bodies â€” pending

preserve readable signatures, emit parse diagnostics, skip the
semantic walk of structurally malformed bodies, and continue independent
functions. Missing annotations are recoverable signature holes rather than a
reason to skip the whole function. Do not mistake manufactured AST defaults for
valid Unit expressions or resolved declarations.

### Q8: Uninitialized locals â€” pending

require initializers in the static-checking subset for this
milestone. Emit an explicit unsupported-feature diagnostic for uninitialized
declarations; defer their definite-initialization and control-flow rules.

## Implementation seams

These organize the implementation; exact Rust interfaces are engineering choices.

1. Syntax exposes declared type forms and statement discard/completion information.
2. Name resolution supplies declaration/use identities and structured failures.
3. Signature collection validates declarations without consulting body inference.
4. Body lowering walks supported syntax in source order, invoking the existing
   solver with precise operand spans and semantic origins.
5. A file-checking entry point coordinates stages and returns diagnostics plus
   body type tables, without terminal output.
6. CLI commands read the file, call the entry point, render diagnostics once, and
   return failure status for a file that fails checking.

## Integration validation

Retain all existing solver tests. New integration tests should exercise actual
source text and resolved identities; CLI tests should exercise a real temporary
file and inspect process output/status.

Acceptance cases should include forward and recursive function references;
independent checking of unused generic functions; vector constructor and push
inference; explicit and implicit return precedence; branch joining and semicolon
discard; invalid annotations preserving signature shape and a single root error;
parse/name/body failures; unsupported syntax; and CLI exit status. Capture,
top-level, and malformed-body cases follow the accepted scope decisions above.

A future main-function entry point with item-only top level is deferred. Named fn
items never capture enclosing locals or generic parameters. Finer recovery within
malformed bodies and definite-initialization checking are later milestones.

## Implemented public output

`compose_types::check_file(&dyn World) -> FileResult<FileCheckResult>` loads the
entry Source, resolves names silently and checks the agreed subset. File access
failures return `Err`; language errors produce an ordinary partial result.

`FileCheckResult` groups its output by phase: `source` contains the `ExprIdTable`
and `ResolutionResult`; `declarations` contains portable declaration data;
`expressions` contains resolved member uses and per-body `TypingResult`s; and
`messages` contains structured errors and warnings. `source_diagnostics()`
converts and sorts errors for presentation. It does not suppress or merge them.

`DeclaredType` preserves Int, Bool, Unit, Vec, Fn and rigid parameter structure;
an erroneous leaf is `Error(DiagnosticId)`. Instantiation imports that cause into
a body's Unknown rather than copying another body's inference state. The
file-wide diagnostic map resolves every Unknown cause. A body's
`external_errors` marks invalidity without repeating declaration diagnostics.

Source examples and expected failures live in
[`examples/type_inference`](../examples/type_inference/README.md).

## Verification

- Source integration tests cover inference, provenance, generics, nested items,
  partial signatures, malformed bodies, completion, mutability and unsupported
  constructs. The existing AST-independent solver tests remain in place.
- CLI tests cover real relative file paths, clean success, failing diagnostics,
  type inspection and runtime execution independent of the checker subset.
- All six valid examples pass `check`; each of the six error examples produces
  its documented single diagnostic.
- `cargo test -p compose-types -p compose-syntax -p compose-resolve -p compose-cli`
  passes, as does `cargo clippy -p compose-types --all-targets --no-deps` (the
  resolver dependency retains its existing dead-code warnings).
- The full workspace suite has one pre-existing runtime failure,
  `test::snippets::closure_capturing`, whose fixture uses `from: 0` as a closure
  parameter. It also fails with the baseline parser. The rest of the workspace
  passes with that test skipped.
