# Type system expansion plan

Status: implementation authorized and the four stages implemented. The sections
below retain the agreed scope and acceptance criteria. Workspace validation is
recorded with the implementation result.

## Settled scope

- `compose-typeinfo` will own everything needed to represent types in the type
  system, including structs, enums, generics, functions, and methods. Builtin
  declarations from `compose-library` and later source declarations will use
  the same model.
- The checker should use that representation where possible. This may require
  substantial changes, including changes to builtin procedural macros.
- Builtin and Compose-defined types must produce the same type-definition
  representation. Reusable method tables, field tables, and related machinery
  must also serve runtime access. Rust-backed and Compose-backed implementations
  may use different backing variants; this is broader than shared static metadata.
  Full runtime table unification may be deferred to a later stage to keep the
  initial foundation manageable.
- The language owns a small core of primitives and interfaces. Libraries supplied
  through `World` provide additional definitions and implementations of those
  interfaces. The core is not a set of replaceable library-selected type roles.
  For these stages, Bool, Int, and String belong to core; Unit and function types
  are intrinsic language forms. Vec-only loop checking avoids an immediate
  iteration interface. No general literal-conversion interface is required yet.
- Longer term, library types may support construction from integer, float, or
  string literals, with a default type defined for each literal category. Move
  literal typing to that model later rather than implementing it in this roadmap.
  This future direction does not bring Float support into the current scope.
- Declared types are nominal. Function signatures are the structural exception.
- `compose-typeinfo` will represent inference variables, rigid generic parameters,
  and incomplete types with originating error identities. Solving state,
  constraint evidence, and diagnostic messages remain checker responsibilities.
  Preserve the distinction between types undergoing inference and completed
  results without duplicating the language's type structure.
- Builtin macros may infer straightforward mappings from Rust, but must support
  explicit Compose signatures where needed. Unsupported mappings must fail macro
  expansion rather than silently becoming error types. Runtime bindings and
  checker metadata derive from the same declaration. The exact authoring contract
  is `#[func(signature = "<T>(Vec<T>, T) -> ()")]`, including the receiver as the
  first positional type. `#[func(runtime_only)]` explicitly excludes a callable
  from static checking until its language features are supported.
- Compatibility with existing Compose source is unnecessary. APIs and source
  behavior may be changed or removed. Update affected documentation and tests;
  migration notes and compatibility layers are not required.
- Design the foundation for later user-defined types and interfaces, while
  initially adding strings and homogeneous vectors to the current scalar support. Full
  user-defined type and interface support belongs to later milestones.
- Float support is outside this roadmap's initial expansion.
- `while` and `for` must return Unit. Loop `else` clauses may later enable
  value-producing loops; a future unconditional `loop` may allow `break value`.
  Neither future construct is part of the initial expansion.
- Existing array literals may construct Vec for now. Their eventual removal is
  the desired direction; this roadmap need not preserve them permanently.
- Plan the work in stages, including expanded syntax coverage such as loops
  and replacement of the runtime Array with a real Vec type.
- Initially support `for` over Vec with a single binding, plus `while`, bare
  `break`, and `continue`. Defer ranges, destructuring, and public iterator APIs.
  Vec iteration may use an internal runtime iterator as a temporary solution.
- Vec's initial checked API is `new`, `push`, `len`, `is_empty`, and temporary
  literals. String support covers literals, annotations, passing/returning values,
  `len`, and `is_empty`. Indexing, optional-result methods such as `get`/`pop`,
  string operators, and public iterator APIs are deferred.
- Remove incompatible heterogeneous-array behavior, including the current
  array-based `enumerate` output. No tuple or Option feature is required to
  preserve these APIs.
- Homogeneity is initially a static guarantee. Runtime Vec storage may remain
  boxed values, and execution remains separate from checking. Runtime enforcement
  and requiring successful checking before execution are deferred. This does not
  defer the necessary Vec replacement or agreed loop-result changes.

## Agreed stage order

Each stage must leave the workspace working. Full runtime table unification,
source-defined types, general interfaces, and broader iteration follow later.

1. **Shared representation.** Put nominal definitions and type representation in
   `typeinfo`, preserving inference and error recovery. Constructed definitions
   prove future struct/enum representation without implementing source syntax or
   execution for them.
2. **Library and checker integration.** Connect library registration through
   `World`, macro-generated declarations, and checker consumption for the current
   supported surface. Prove replacement-library support before expanding language
   coverage, subject to the fixed language core.
3. **Vec and strings.** Replace runtime Array with real Vec, add strings to static
   checking, and temporarily interpret existing array literals as Vec construction.
4. **Loops.** Implement Unit-returning `while` and Vec-based `for` in checker and
   evaluator together, including bare break and continue.

## Existing guarantees to preserve

The current typing specifications establish independent generic body checking,
constraint precedence, partial type and signature recovery, and diagnostic cause
propagation. Moving representation into `compose-typeinfo` must account for
these guarantees rather than losing them through its existing plain error type.

## Stage deliverables and acceptance criteria

### 1. Shared representation

Define nominal declaration identities and reusable descriptions for generic
parameters, structs, enum variants, fields, functions, and methods. Express applied
types through declaration identity and type arguments. Keep function signatures
structural. Move the checker's type structure into the shared model while keeping
solving behavior in `compose-types`; do not replace diagnostic-backed partial
information with the old plain `Ty::Error`.

Acceptance:

- Two distinct declarations with the same name or fields remain different types.
- Generic parameters retain binder identity and remain rigid in generic bodies.
- Constructed generic struct/enum definitions and member signatures use the same
  schema intended for builtin declarations. Source-level struct/enum checking is
  not required in this stage.
- Inference variables and unknown leaves preserve surrounding known structure.
  Completed type results cannot accidentally expose live inference state.
- Existing inference, constraint-order, partial-signature, and diagnostic-recovery
  tests continue to pass against the shared representation.

### 2. Library and checker integration

Register library-owned declarations through `World` and consume their signatures
and identities in checking. Replace checker-owned Vec/new/push declarations with
registered metadata. Design the minimal macro declaration surface for explicit
Compose generics, signatures, and receiver mutability, then generate runtime
bindings and checker metadata from those declarations. Automatic Rust mappings
remain conveniences; unsupported mappings are macro errors.

This stage wires the current supported surface and prepares core String metadata;
String source checking and the real runtime Vec are delivered in stage 3. Any
temporary adapter must be explicit and have its removal assigned to stage 3.
Do not add a `typeinfo` dependency on the evaluator or runtime Value. Full shared
runtime dispatch and backing representation remain a later design.

Acceptance:

- A custom `World` library supplies a nominal type and callable metadata that the
  checker actually uses; same-name unrelated declarations are not conflated.
- Library-owned types and members absent from the supplied library are not
  silently synthesized by the checker. Fixed core primitives remain available.
- An explicit generic builtin signature preserves element and receiver types;
  an unsupported Rust mapping fails clearly rather than producing an error type.
- Existing mutability rules and independent body checking remain intact.
- CLI checking and editor/pipeline type consumers work with the shared output.

### 3. Vec and strings

Make Vec a library-defined nominal generic type and align its limited runtime
surface with the checker. Reuse boxed runtime storage without adding per-operation
runtime type enforcement. Remove the stage-2 transition adapters and obsolete
Array-facing definitions. Update affected tests, documentation, and examples.

Acceptance:

- Vec construction, push, length, and emptiness use registered member signatures.
- `[1, 2]` checks as `Vec<Int>`; mixed literals and conflicting pushes are rejected.
  Empty construction shares inference with later uses; unresolved element types
  retain the existing annotation diagnostic behavior.
- String literals, annotations, parameters, results, `len`, and `is_empty` check
  and execute. String/Int mismatches preserve ordinary diagnostic provenance.
- Unsupported indexing, optional-result APIs, operators, and iterator APIs do not
  acquire misleading successful type results.
- Heterogeneous-array APIs are removed or excluded from the supported surface,
  including the old `enumerate` representation, without adding Option or tuples.
- Execution remains available independently of checking; this stage makes no
  runtime homogeneity guarantee for unchecked programs.

### 4. Unit-returning loops

Check `while` conditions against core Bool. For `for`, require the registered Vec
type and bind a single loop variable to its element type, using the existing
internal iteration machinery. Preserve its existing iteration behavior apart
from the agreed Unit result. Track loop-control destinations independently from
function return and expression value typing.

Acceptance:

- Zero or multiple iterations and early bare break all produce Unit in both
  checker and evaluator; body values are discarded.
- Non-Bool conditions, unsupported iterables, valued breaks, and break/continue
  outside a loop receive diagnostics.
- Nested break/continue target the enclosing loop, while return still exits the
  function. A nested function does not inherit an outer function's loop context.
- Vec element types reach loop bindings and constrain body operations; body
  errors are checked even when the runtime might perform zero iterations.
- Loop expressions used where a non-Unit value is required fail normally.
- No range, destructuring, public Iterator, loop-else, or unconditional-loop
  support is needed to complete this stage.

## Validation and follow-up boundaries

For each stage, run the affected crate tests and workspace build checks. Retain
source-level diagnostic tests and add focused cross-layer tests at registration,
macro, CLI, and evaluator boundaries as they change. Update examples and docs with
behavior changes. Full runtime unification is not a prerequisite for these checks.

Later work includes shared runtime member dispatch and backing, source-defined
types, general interfaces, literal construction and defaults, Float, public
iterators and their termination model, ranges, richer Vec/String APIs, removal of
array literal syntax, and value-producing loop forms. Exact Rust layouts, macro
attribute spelling, and allocation strategies are implementation design choices
within the settled contracts; they are not additional language features.

## Repository findings motivating the plan

These describe the baseline before implementation.

- Runtime functions already distinguish native callbacks and Compose closures,
  but runtime type objects currently wrap native-only static metadata.
- Runtime Array stores heterogeneous values. Iterator `enumerate` produces
  potentially heterogeneous `[index, item]` arrays, so a homogeneous Vec
  replacement requires changing or removing that API.
- Runtime `while` and `for` currently return Unit for zero iterations and the last
  body value otherwise; `break value` can override the result. Update the evaluator
  to the agreed Unit semantics as part of loop support.
- Float exists in old type metadata and macro mappings, but the current runtime
  Value has no Float variant. Float support would be runtime expansion, unlike
  support for strings; Float is deferred.

## References

- [Existing typing semantics](static-typing-spec.md)
- [Existing AST and pipeline integration](ast-typing-integration-spec.md)
- [Accepted user-defined class and extension design](user-defined-types-design.md)

The later class design supersedes this completed foundation plan's mutable-receiver
contract. ADR 0008 and the user-defined-types design define `mut` as local binding
reassignment only; removing mutable-place requirements from existing callable metadata,
checking, and runtime dispatch is part of the next implementation milestone.
