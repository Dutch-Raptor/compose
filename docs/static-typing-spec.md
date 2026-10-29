# Compose static typing specification

The [output callables milestone](output-callables-milestone-design.md) supersedes
this initial document's exclusion of source-level `!`, fixed-positional-only
callables, and unreachable-tail result constraints.

The later [type system expansion](type-system-expansion-plan.md) builds on these
inference rules with shared nominal declarations, library-provided members,
String and Vec literals, and Unit-returning loops. The initial scope below records
the first solver milestone, not the current source coverage.

Status: the initial AST-independent implementation is complete in compose-types,
including branch joining and error recovery. This document records the agreed
semantics and TDD acceptance criteria. See the [crate guide](../compose-types/README.md)
for the concrete API and a runnable example.

## Purpose and core principles

Build a small static type checker in compose-types, using TDD and resolved
identities from compose-resolve. Infer aggressively within function bodies,
explain conflicts at their source, and preserve useful information in erroneous
programs.

1. **Self-contained declarations.** Every function declares its parameter and
   return types. Checking a body requires available signatures, not checked callee
   bodies. Generic definitions are valid independently of their usages.
2. **Earlier requirements establish types.** An accepted constraint is not revoked
   by a later conflict. Source-order semantic requirements determine precedence,
   even if an implementation uses a different equivalent schedule.
3. **Atomic equalities.** A conflicting structural equality contributes no
   inference. Earlier accepted equalities remain in effect.
4. **Inference owns provenance.** Every requirement has an origin and inferred
   facts retain their evidence. Diagnostic blame does not depend on internal
   representatives or post-hoc syntax-specific heuristics.
5. **Preserve partial information.** Keep every known part of a type and represent
   unavailable parts as Unknown.
6. **Dependencies explain suppression.** Checks blocked by an existing error
   propagate its cause instead of emitting cascades. Independently checkable
   conflicts still emit errors. This is a property of the type model.
7. **Minimize annotations.** Share inference across aliases and uses; request an
   annotation at the earliest originating definition of a shared unresolved type.

See [ADR 0001](adr/0001-body-inference-and-return-expectations.md) for precedence
and [ADR 0002](adr/0002-preserve-partial-types-for-error-recovery.md) for recovery.

## Initial scope

Include structural equality, inference variables, calls, generic signature
instantiation, generic body checking, completeness checking, partial type tables,
structured diagnostics, and conversion to source diagnostics.

Branch result compatibility is required: an if-expression whose value-producing
branches have incompatible types must fail. Produce ordinary equality constraints
with branch-specific provenance, not a special branch solver relation.

Ordinary types:

    Int
    Bool
    ()                         // Unit
    Vec<T>
    fn(T1, ..., Tn) -> R        // Fixed arity; parameters may be named

The checker also distinguishes:

| Concept | Meaning | Behavior |
| --- | --- | --- |
| Inference variable ?T | A type not yet inferred inside this body | Later accepted constraints may resolve it |
| Declared parameter T | An arbitrary fixed type in a generic definition | Cannot be specialized by the body; identified by its resolved declaration |
| Unknown | Unavailable type information associated with a recorded error | Preserves a hole through dependent checking and downstream output |

Unknown is not an inference variable, a source-level dynamic type, a top type, an
implicit conversion, or proof that a requirement is satisfied.

Use strict equality. Functions match in arity, corresponding parameters, and
return type. Vectors match in element type. There is no subtyping, implicit
conversion, numeric defaulting, or local polymorphic generalization. Integer
literals have type Int and Boolean literals have type Bool.

Exclude AST constraint generation, method discovery, extension resolution,
interface solving, numeric overloads, user-defined types, ownership/borrow
checking, control-flow/reachability analysis, closure lowering, typed IR
construction, and CLI integration. Examples containing methods or branches are
represented by hand-built resolved operations and ordered requirements.

## Input and identity boundary

A body inference session receives:

- The function's declared parameter/return types and generic parameter identities.
- Available callable signatures keyed by compose_resolve::SymbolId.
- Local binding identities (SymbolId) and expression identities (ExprId).
- Ordered semantic requirements with expected/actual roles and source origins.
- Origin locations for inference holes that might need annotations.

Use the resolver's identity types. Do not perform name lookup or create a second
resolution system. Textual names are diagnostic display information, not identity.
Fixtures may construct these ID types without invoking the resolver or parsing.

Assign explicit per-body requirement order. Numeric IDs, packed spans, file
interning order, and hash iteration do not determine precedence. IDs belong to
their resolution session; no cross-build stability is assumed.

Make signatures available before checking users. Imported bodies need not be
checked first. Every body still needs checking when checking the program,
including unused generic bodies. Forward references and recursion must not require
learning a signature from a body.

## Constraint ordering and solving

### Requirement order

Process sibling operands left-to-right. Each operand contributes its internal
requirements before the containing operation checks it. After producing operands,
a call checks callable shape/arity and submits argument equalities in parameter
order. Return expressions are checked at their return sites.

A return declaration is available from the outset, but equality with a particular
returned expression is introduced at that expression. There is no special return
pass or higher/lower priority assigned to returns.

Local annotations are requirements at their declarations. An explicit annotation
remains known even if its initializer fails to match it, just as a callable's
declared return type remains known when a call argument is wrong.

### Ordinary equality

For each equality, compare its types against the accepted state:

1. Follow existing substitutions and recursively match the structures.
2. Tentatively bind inference variables, preserving evidence for each binding.
3. Reject a binding that creates an infinite type, including indirectly through
   other variables (the occurs check).
4. On success, retain the changes.
5. On a concrete conflict, roll back this equality's changes and record the failure
   at its origin. Continue with later requirements.

Error-derived Unknowns extend this relation with the blocked outcome specified
below. A blocked comparison can retain independently established information;
it cannot claim that the whole equality has been proved.

Mathematical equality is symmetric. Expected/actual diagnostic roles come from
the originating operation, not which variable becomes an internal representative.

Unresolved inference variables do not make an equality unusable. Shared variables
and structural links let later requirements resolve earlier expressions without
revoking successful equalities. No separate backward pass or method-obligation
worklist is required for ordinary equalities in this milestone.

Collection followed by solving and an equivalent incremental API are both
possible. Observable behavior must match the ordered model. Rollback data
structures, interning, and exact Rust API spellings are implementation choices.

### Atomicity and function-valued arguments

Each ordinary call argument is a separate requirement. If argument three fails,
successful equalities for arguments one and two remain accepted.

A single function-valued argument is one structural equality:

    fn returns_bool<T>(x: T) -> Bool { true }
    // needs_int_fn expects fn(Int) -> Int.
    let f = returns_bool; // fn(?A) -> Bool
    needs_int_fn(f);

Matching fn(?A) -> Bool against fn(Int) -> Int may tentatively bind ?A = Int.
The return mismatch rejects the whole argument equality, so that tentative binding
does not survive.

If nothing else constrains f, finalization also requests an annotation where f
originated. If a later f(true) succeeds, ?A becomes Bool and there is no remaining
incompleteness; the earlier mismatch remains. This is structural atomicity, not a
callback-specific recovery rule.

## Generics and function values

Generic parameters have declared identities scoped by their signature's binder
list. During definition checking, treat them as fixed abstract types. A parameter
matches itself; distinct parameters or a parameter and a concrete type do not match
merely because a call site could choose those types. A local inference variable
may resolve to a declared parameter.

    fn identity<T>(x: T) -> T { x }                   // Valid, including unused.
    fn empty<T>() -> Vec<T> { Vec::new() }            // Valid: element becomes T.
    fn apply<T, U>(f: fn(T) -> U, x: T) -> U { f(x) } // Valid without bounds.
    fn bad<T>() -> T { 4 }                           // Invalid for arbitrary T.
    fn different<T, U>(x: T) -> U { x }              // Invalid for arbitrary T, U.

Unbounded generics can pass, return, store, and apply values through known
signatures; they are not limited to collections. Future bounds will supply
additional facts while checking definitions.

At each reference to a generic declaration, replace each bound parameter with
one fresh inference variable consistently throughout the instantiated signature.
Different references get independent instances. Definition state is never shared
with caller inference state.

Vec::new() calls the constructor; Vec::new denotes the function. A local binding
stores one monomorphic instance shared by all uses:

    let make = Vec::new;
    let mut a = make();
    let mut b = make();
    a.push(4);
    b.push(true); // Conflict: both results share make's element type.

Instance method paths are unbound function values: `String::len` has a receiver
parameter, and `Vec::push` has type `fn(self: Vec<Item>, value: Item) -> ()`.
Calling `value.method(args)` is equivalent to `Type::method(value, args)`. The
receiver stays the first parameter when the method is stored or passed to another
function. A source parameter's `mut` modifier controls reassignment of its local
binding inside the function. It imposes no requirement on the argument expression
and is not represented in the structural function type.

Two direct constructor references instead get independent element variables.
Successful generic-body output may contain declared parameters such as Vec<T>;
this is complete information, not an inference failure.

## Required inference and blame examples

    fn foo() -> Vec<Int> { Vec::new() }

The return requirement fills the constructor's unresolved element type.

    let mut v = Vec::new();
    let x = 4;
    v.push(x);

The push establishes Vec<Int>.

    let a = true;
    let b = a;
    let mut c = 4;
    c = b;

Highlight the assignment RHS b. Earlier definitions explain the conflicting types;
they must not become the primary error because equalities were merged.

    let mut v = Vec::new();
    v.push(4);
    v.push(true);

Highlight true, with the earlier push explaining why Int is expected.

    fn foo() -> Vec<Bool> {
        let mut v = Vec::new();
        v.push(4);
        v
    }

Highlight the final v: expected Vec<Bool>, found Vec<Int>. The push explains the
established type. The return declaration does not move the error backwards.

    fn foo(flag: Bool) -> Vec<Bool> {
        let mut v = Vec::new();
        if flag { return v; }
        v.push(4);
        v
    }

The early return first establishes Vec<Bool>. Highlight 4 in the later push,
citing the early return. The final return matches the retained type. Explicit and
implicit returns follow the same earlier-constraint principle.

If take_ints(v) precedes v.push(true), the push conflicts. If the push precedes
take_ints(v), the call argument v conflicts. Calls do not retroactively override
earlier accepted requirements.

## Branch result joining

### Ordinary branch equality

    let a = if (some_bool) { 4 } else { false };

This must fail type checking. Joining branches contributes equality constraints
to the same solver as calls, assignments, annotations, and returns. Record that a
constraint originates from a branch result, identifying the conditional, branch,
and value location. Provenance supplies the explanation; the solver must not use
the branch origin to change equality or recovery semantics.

Ordinary value-producing branches must agree on the if-expression's result type;
there are no union types, implicit conversions, or common-supertype searches in
this milestone. This is expressible in AST-free fixtures and does not require a
general control-flow graph or reachability analysis.

Require a Bool condition. For an if-expression with explicit else, create a shared
fresh result variable for the normally completing alternatives.
Require each normally completing branch value to match that result, in lexical
branch order, using the same transactional equality and provenance rules as other
requirements. Each branch is a separate requirement, like each call argument.

For the example, the first branch establishes Int and the second conflicts:

    ?Result = Int  // Accepted, evidence at 4.
    ?Result = Bool // Rejected, primary error at false.

The existing first-accepted-constraint rule retains Int for the expression
and a, while preserving invalid status and the mismatch diagnostic. Matching
branches such as Vec<?T> and Vec<Int> can infer the unresolved element normally.
Enclosing requirements apply after the conditional's own requirements, consistent
with the agreed operand-before-containing-operation order.

### Unknown branches

A known Int branch establishes an Int result when the other branch is Unknown,
regardless of branch order. Preserve the erroneous branch itself as Unknown and
its original diagnostic without an extra branch mismatch. Generalize this to
preserving independently known structural parts.

This follows the ordinary equality/recovery model: encountering Unknown records
an error dependency without permanently binding a still-inferable slot to Unknown.
Other equalities may establish that slot's type. The same rule applies to all
origins, including calls and branch results.

### Branches without normal completion

A branch that returns from the enclosing function contributes no normally
produced value to the conditional's runtime completion. Its return value is
checked against the enclosing function's signature. Type checking and completion
are separate facts: an explicit tail expression after a terminating statement
still participates in ordinary branch-result equalities, even though it cannot
run. A branch with no typeable tail, such as a block ending in `return`, contributes
no branch-result equality. If no branch completes normally, propagate that
completion fact while retaining any type constraints from syntactic tail values.
This distinguishes absence of a runtime value from Unit without adding a
source-level Never type or requiring full reachability analysis now.

For example, `return 4; "hello"` in an `Int` function still reports the tail's
`String`/`Int` mismatch. In an if-expression, an unreachable tail likewise
participates in the branch equality against the other branch's result.

An expression required as a condition must both have type Bool and complete
normally. A return-only block cannot serve as an `if` condition; do not treat
non-completion as a value that coerces to Bool.

### Missing else and explicit value discard

A missing else supplies an implicit Unit alternative, fixing the conditional's
result type to Unit. Require any typeable syntactic then-branch result to equal
Unit, including one after a terminating statement. This is an ordinary equality
with an origin identifying the implicit alternative and the then value; the syntax
determines the requirement, not a special diagnostic policy.

    let a = if condition { 4 };  // Error: then branch must match implicit ().
    let b = if condition { 4; }; // Valid: semicolon discards 4; b has type ().

In the first example, highlight the then value and explain the implicit Unit
alternative. The conditional's required Unit type remains known despite the
invalid then branch. A semicolon after the whole conditional does not retroactively
discard the value inside its then block or bypass branch compatibility.

A semicolon explicitly discards an expression's value. A normally completing block
with no trailing value produces Unit. The discarded expression must still be
checked, including completeness of its inferred types. Neither a semicolon nor
absence of a trailing expression makes a returning branch complete normally.

An if without else whose then branch returns still has a normally completing
implicit Unit alternative. An if with explicit else where both branches return
has no normal result, as described above.

## Unknowns, recovery, and completeness

### Finalizing inference holes

Do not turn an unresolved constructor into Unknown while later requirements can
still infer it. Complete ordered inference first.

For each shared unresolved type, choose the earliest originating definition and
request an annotation there. Equating two independent constructor element variables
creates one shared requirement for an annotation. Aliases and uses are not new
origins. Representative selection must not affect ownership.

Completeness diagnostics are owned by originating definitions. If several distinct
unresolved types have the same owning definition, issue one diagnostic describing
its missing parts together. For example, an unused function value of type
fn(?A) -> ?B needs one annotation request, while its parameter and return holes
remain distinct. A shared diagnostic must never equate unrelated type holes.

Do not attach downstream uses to an incomplete-inference diagnostic. Suggest an
annotation at its originating constructor/definition. Do not invent a concrete
type for a machine-applicable fix when that is precisely the missing information.

A failed equality does not exempt an otherwise unresolved variable from
completeness checking. The function-valued argument example may therefore produce
both a mismatch and an origin-side inference error. An unavailable type already
associated with an error instead follows the dependency recovery rules, without
a second annotation diagnostic for that same dependency.

### Preserve structure and ownership

Replace missing parts, not entire containing types:

    let v = Vec::new();
    let alias = v;
    let nested = wrap(alias); // wrap<T>(T) -> Vec<T>

    v:      Vec<Unknown>
    alias:  Vec<Unknown>
    nested: Vec<Vec<Unknown>>

There is one originating inference problem. Aliasing and wrapping preserve that
identity without introducing use-site diagnostics.

Future forms follow the same rule: Result<Vec<HashMap<Unknown, Unknown>>, Unknown>
still exposes useful result, vector, and map structure. This does not add Result
or HashMap to the initial supported types.

Every error-derived Unknown refers to an existing structured diagnostic, or an
existing cause that owns one. Repeated occurrences may share a cause; independent
holes can have different causes despite displaying the same word. Unknown cannot
silently allow an erroneous body to appear successfully checked.

### Known types survive invalid uses

    fn number(x: Int) -> Int { 4 }
    let n = number(true); // Argument error.
    let copy = n;

Both n and copy retain Int. The signature determines the result independently of
the argument error. Preserve the invalid call and its error in downstream program
structure without erasing known types.

Type information and validity are separate facts: a body can contain only known
types and still fail checking.

### Unavailable results and dependent checks

    let x = 4(); // Cannot call an Int: root error, unavailable result.
    let y = x;
    let z = identity(y);
    consume_int(z);
    consume_two_ints(z, true); // Independently wrong second argument.

x and its direct alias y retain the unavailable type associated with the invalid
call. The fresh type parameter of identity initially has an error dependency from
its argument, but can still be inferred. consume_int establishes that parameter
and z as Int. This does not establish the actual type of x/y or validate the
identity argument: that argument requirement remains blocked by the original error.
The independently wrong Bool argument still produces a diagnostic.

Without a later constraint supplying its type, identity's parameter and z finalize
as Unknown associated with the original error, without an annotation cascade.

### Error dependencies do not freeze inference variables

Comparing an inference variable with an error-derived Unknown is blocked and
records the dependency, but does not bind that variable to Unknown. A later known
constraint may still infer the variable. If it remains unresolved at finalization
because of existing error dependencies, output Unknown carrying those causes
instead of creating another annotation diagnostic for the same dependency.

The original unavailable value is never changed into a known value merely because
another expression's slot becomes inferable. Likewise, retaining a cause for a
blocked requirement does not erase independently established type information.

This applies recursively. When an inference slot learns a structure such as
Vec<Unknown>, it learns the Vec shape while unavailable positions retain their
error dependencies and remain open to independent inference. Another equality
with Vec<Int> can establish the slot as Vec<Int>, while the original erroneous
branch or argument remains Vec<Unknown>. Do not copy terminal Unknown leaves into
an inference slot in a way that prevents this further inference.

For example, ?Result = Unknown followed by ?Result = Int infers Int. Reversing
these requirements retains Int as well. This is the same core rule for branches,
generic calls, and other equality origins; the origin only explains the requirement.

The core relation has three outcomes:

| Outcome | Meaning | Consequence |
| --- | --- | --- |
| Satisfied | Available types and inferred facts establish the requirement | No failure |
| Conflicting | Available information proves a mismatch | Record the conflict; roll back the equality |
| Blocked | Existing errors make necessary information unavailable, with no concrete conflict | Preserve independent inference, propagate existing causes; no duplicate error |

Do not stop examining known portions merely because another portion is Unknown.
A known shape/arity mismatch or known incompatible sibling remains checkable.
Unknown is not permission to accept arbitrary code as well-typed.

### Partially blocked structural equality

Compare these function types:

    Actual:   fn(Unknown, ?T) -> ()
    Expected: fn(Int,     Bool) -> ()

The first parameter is blocked by an existing error. The second independently
establishes ?T = Bool. Retain that inference and classify the overall requirement
as blocked, without a new diagnostic. Preserve Unknown; do not turn it into Int.

If any known component conflicts, reject the whole equality and roll back all
tentative inference from that equality, including independently matching siblings.
Do not retain new error-dependency links from a rejected equality to suppress
otherwise unresolved types; rejected constraints contribute no information.
Earlier accepted constraints and their causes remain intact. A concrete conflict
therefore takes precedence over a blocked component when determining the outcome.

Only facts justified by matching available components are retained from a blocked
comparison. Do not record the full structural equality as a proved fact. Keep
evidence for retained facts tied to their matching components so that a later
diagnostic does not claim that an unavailable part was checked successfully.

## Structured diagnostics

Record fully structured errors and convert to compose_library::SourceDiagnostic
at presentation boundaries. Do not encode semantic fields only in strings or
use the renderer to decide which solver failures exist.

Structured information must support:

- Failure kind: type mismatch, arity mismatch, non-callable type, infinite type,
  or incomplete inference.
- Primary semantic origin and source location.
- Origin category, including branch-result equality, for explaining the reason
  a requirement exists without changing its solver behavior.
- Expected/actual types where applicable and the structural position of a conflict.
- At most one first-establishment explanation for the conflicting component,
  retained across aliases.
- Declaration and call context, separate from inference evidence.
- Unknown ownership, annotation advice, and safe fixes when possible.

Each known component retains the requirement which first established it. A
compatible equality or a transfer of already-known information adds no new
establishment. Unresolved aliases retain shared identity without an inference
explanation. Structural components retain independent provenance, and failed
equalities roll back provenance together with type bindings.

Stop an equality at its first incompatible component. Explain the required fact's
first establishment, or the supplied fact's establishment if the required fact
was not inferred. Thus each diagnostic contains at most one inference explanation;
the renderer does not trim a history of supporting labels.

An origin may also identify the resolved binding being constrained, the written
type requirement, and the enclosing function or method call. For example, an
early return explains that it infers `values` as `Vec<Bool>` to match the declared
return type, with a separate label on that annotation. A later incompatible push
labels the bad argument and the `push` name ("arguments to this method are
incorrect"); the receiver is not another inference site.

Mismatch diagnostics explain the established type and the incompatible
requirement, presenting a concise causal explanation. Unknown
diagnostics report the originating definition without listing downstream uses.

Primary locations are incompatible arguments, assignment RHS expressions,
annotated initializers, returned expressions, or branch values, supplied by
semantic requirements.
They cannot shift to earlier declarations merely because variables were merged.

Use explicit requirement/origin order and structural position for deterministic
diagnostics and evidence. Exact prose and error-code numbers are not fixed here.

## Output and downstream IR

Each body produces a result, including after errors:

    BodyTypingResult
      expression_types: ExprId   -> Type
      binding_types:    SymbolId -> Type
      diagnostics:     structured typing errors
      status:          valid or invalid

Output types retain primitives, vectors, functions, declared parameters, and
diagnostic-associated Unknown leaves. Solver variables and substitutions stay
private; no live unresolved inference variables escape finalization. Instantiated
function references appear in the expression table. Declaration schemes remain in
the signature environment; local binding types are not schemes.

Preserve the producer's no-normal-completion fact alongside typing information for
returning expressions/branches. Such an expression has no normal value type to
enter into the table; do not fabricate Unit, Unknown, or an unresolved variable for
it. Its returned operand still has an ordinary expression type. The concrete API
may represent this distinction explicitly or retain it in the input/output program
structure; it must distinguish non-completion from missing typing information.

Valid status requires complete checking without conflicts, blocked requirements,
or Unknown parts. Fixed generic parameters are complete types and do not make a
body invalid. A result with errors still exposes every type that can be determined.

Downstream IR construction consumes these tables and resolved program structure.
It remains possible after typing errors, preserving invalid operations and known
types for tooling. The solver does not own or construct that IR. Actual lowering
is deferred with AST integration. Executable code generation requires a valid
checked program.

Separate call-selection, coercion, and dispatch tables are deferred until a
concrete consumer needs them. The initial caller supplies resolved targets; there
is no method/overload selection result to invent.

## TDD harness and acceptance criteria

Test the public body inference/finalization and diagnostic-conversion boundaries,
not private unifier data structures. Write one failing behavior test, implement
enough to pass it, then take the next case. The matrix below is a plan, not a
requirement to write all tests before implementation.

The AST-free builder supplies named symbols, expression IDs, signatures, type
variables, explicit requirement order, and source origins. Source text supports
locations/rendering, not constraint generation.

Span::fake and FileId::fake provide attached locations with a shared synthetic
file and distinguishable ranges. Repeated Span::detached() values cannot test
precise locations. Existing
rendering may use parsed Source objects for a few presentation fixtures, but
inference and constraint generation must not inspect those ASTs.

Assert types and structured fields directly: kind, expected/actual types, primary
location, first-establishment evidence, and annotation advice. Keep a few rendered examples
rather than making every test depend on exact wording.

| Case | Required observation |
| --- | --- |
| Constructor returned as Vec<Int> | Element inferred as Int |
| Constructor followed by push(4) | Element inferred as Int |
| Bool through aliases assigned to Int local | Error at RHS, with causal evidence |
| push(4), then push(true) | Error at true; earlier push explains Int |
| take_ints(v), then push(true) | Error at true |
| push(true), then take_ints(v) | Error at argument v |
| push(4), then final return as Vec<Bool> | Error at returned v |
| Early return as Vec<Bool>, then push(4) | Error at 4 |
| if-expression producing Int and Bool | Ordinary equality failure at false; earlier 4 explains Int |
| Matching branch types and Vec<?T>/Vec<Int> branches | Matching result; ordinary element inference |
| Unknown branch and Int branch, in either order | Result Int; erroneous branch remains Unknown; no extra diagnostic |
| Vec<Unknown> branch and Vec<Int> branch, in either order | Result Vec<Int>; preserve original erroneous branch and cause |
| One branch returns, the other produces Int | Result Int; return checked separately |
| Both branches return with no trailing values | No normal result or annotation hole |
| Returning branch has a dead tail incompatible with a value branch | Ordinary branch-result mismatch at the dead tail |
| Return-only block used as a condition | Error: condition must complete normally with Bool |
| Missing else with then value 4 | Error at then value: expected Unit; conditional retains required Unit |
| Missing else with then block 4; | Valid Unit result; discarded expression still checked |
| Missing else with returning then branch | Implicit Unit alternative determines normal result |
| Non-Bool condition | Ordinary equality failure against Bool |
| Separate Vec::new references | Independent element inference |
| Constructor stored in make and used twice | Shared monomorphic element type |
| Matching nested vectors/functions | Structural propagation in both directions |
| Different function arities | Structured arity failure |
| Direct and indirect recursive type equations | Infinite-type failure without state corruption |
| Failed function-valued argument | No tentative parameter binding survives |
| Later valid use after failed argument | Type can resolve; earlier error remains |
| Earlier valid arguments, later invalid argument | Earlier inference remains |
| Unused valid generic body | Checks with abstract parameters |
| Generic body returning Int for arbitrary T | Fails regardless of usages |
| Distinct abstract T and U equated | Fails without specialization |
| Constructor returned as Vec<T> in generic body | Local inference resolves to abstract T |
| Unused unconstrained constructor | Origin-side annotation diagnostic |
| Unknown aliases and nested wrappers | Shared cause, preserved structure, no use-site errors |
| Two constructors joined by equality | Earliest origin owns annotation request |
| Known return signature with wrong argument | Result retained; body invalid |
| Non-callable expression chained through identity without later type information | Root cause propagates; no annotation cascade |
| Unknown passed to identity, then result passed to consume_int | Generic result inferred as Int; source Unknown and root error retained |
| Unknown-linked inference slot later constrained to Int, in either order | Preserve Int without rewriting original Unknown |
| Unknown beside independently wrong argument | Root error plus independent mismatch |
| Blocked function component beside inferable component | Infer the known component; preserve Unknown; no extra diagnostic |
| Blocked component plus known conflict and tentative inference | Report conflict; roll back this equality's tentative inference |
| Several independent inference holes owned by one definition | One annotation diagnostic; holes remain distinct |
| IDs renumbered/internal representative changed | Same types and source diagnostics |
| Successful output | No inference holes, Unknowns, conflicts, or blocked requirements |
| Erroneous output | Tables emitted; invalid status and causes preserved |

Stages: equality/aliases; structures/occurs checks; ordered transactions/provenance;
generic definitions/uses and calls; finalization/recovery; diagnostic conversion
and acceptance fixtures.

## Extension boundaries and repository constraints

Keep the small type model in compose-types. Reuse resolved identities and leave
the broader compose-typeinfo model intact. Add a metadata adapter when integration
needs it. Current dependencies permit a SourceDiagnostic adapter in compose-types;
moving resolver expression IDs down into shared metadata creates dependency issues.

Future interfaces have separately declared implementations and support dynamic
types and generic bounds. Implementation selection must respect imports; do not
assume a global type/interface-to-implementation map is sufficient. Extension
functions will be imported individually. Keep candidate discovery outside equality
solving and preserve resolved callable identity.

Future user types need nominal identities and type arguments. Future numeric
types need distinct identities, literal constraints, and explicit defaulting and
conversion policies. Defer those features and their detailed semantics. Preserve
type structure and provenance so later constraints and side tables can extend
this design.

Repository integration facts:

- compose-resolve supplies SymbolId (reexported from compose-typeinfo), ExprId,
  and expression-to-symbol mappings.
- Resolver traversal predeclares functions, resolves their names/bodies, then
  statements; it is not this specification's constraint order. Imports are
  currently ignored, so signature import orchestration is future integration work.
- Generic parameters already get resolved identities, but current shared types
  lack the fixed abstract parameter representation needed here.
- Several integer aliases collapse to one runtime type; future distinctions need
  explicit integration changes.
- Syntax allows missing function annotations. Mandatory source signatures belong
  to later signature validation; fixtures supply declared signatures directly.
- Span::new is crate-private and Source::new parses immediately. This affects the
  fixture adapter, not inference semantics.
- Before this session, the working tree already contained a reduced compose-types
  scaffold and deleted solver modules. CLI consumers still reference removed APIs.
  Preserve these user changes; CLI repair is outside this milestone.

## Design closure and implementation boundary

The design questions raised in the interview are settled, including ordinary
equality for branch joining, implicit Unit alternatives, explicit semicolon discard,
and inference through slots with existing error dependencies. Superseded recovery
recommendations have been replaced by the agreed uniform rule. Exact Rust API names,
data structures, and wording remain engineering choices constrained by the contract.

Future language features are deliberately deferred, not implicitly specified.
Implementation should follow the agreed public test boundaries one behavior at a
time. If implementation exposes a contradiction, revise the core model and its
acceptance cases rather than adding a diagnostic-specific exception.

The implementation uses incremental, source-ordered transactions, body-owned
inference variables, declared signature instantiation, and structured partial
type tables. Public-boundary tests cover the acceptance behaviors above. AST/CLI
integration and downstream IR construction remain separate milestones.

## References

The Rust compiler guide describes [inference variables and unification](https://rustc-dev-guide.rust-lang.org/type-inference.html)
and [signature collection versus body checking](https://rustc-dev-guide.rust-lang.org/hir-typeck/summary.html).
Its [type representation](https://rustc-dev-guide.rust-lang.org/ty.html) distinguishes
generic parameters, inference variables, and error types associated with reported
errors. These inform the design; they do not define Compose semantics or guarantee
Rust's diagnostic scheduling matches the rules above.
