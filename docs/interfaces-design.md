# General interfaces design and implementation plan

Status: implemented in logical, independently checked commits. The user guide is
[Interfaces, concrete members, and conversions](interfaces.md); the complete
[example](../examples/general_interfaces.cmps) passes the CLI's static checker.

Validation on 2026-10-02: workspace tests (including CLI, editor protocol, and
error-code documentation tests), all-targets workspace checking, and formatting
checks passed. Before the syntax evaluator was retired, the example printed
`label true`, `true false`, `7`, and `12`; that result is historical until typed-IR
execution is restored.
Strict Clippy was also attempted and reports workspace lint violations; this
milestone does not claim a lint-clean workspace. A file-ID allocation race found
during parallel module tests was fixed and committed independently.

## Scope and core contracts

Complete general interfaces using conversion, mixed interfaces, and cross-type
equality as acceptance cases. Compose language quality takes priority over
automatic generation from Rust. Explicitly registered Rust conversions are in
scope; making Compose-defined classes satisfy actual Rust trait bounds is not.

Language-linked contracts, including Display and `PartialEq<Rhs>`, remain in the
language core. Bool, Int, String, Unit, function types, and current literal typing
retain their existing core/intrinsic status. Ordinary `From<T>` and `Into<T>`
interfaces belong to the selected library. Replacing the standard library changes
its definitions, implementations, adapters, and prelude without redefining the
contracts used by language syntax.

Automatically import the selected library's prelude into every module as the
lowest-priority naming layer. Local declarations and explicit imports win;
competing explicit imports follow normal ambiguity rules. Imports, aliases, and
shadowing do not change the identity of a language-linked operator contract.
No configurable language-role registry is needed in this milestone.

## Members and bounds

Restrictions belong to members, not entire interfaces:

```compose
interface Named {
    fn name(self) -> String;
    concrete fn same(self, other: Self) -> Bool;
}
```

Require `concrete fn` for:

- Nonreceiver `Self` parameters and receiver methods returning `Self`, including
  nested occurrences such as `Vec<Self>` or function types.
- Associated functions.
- Generic interface methods.
- Methods with additional call-site conditions.

Detect these requirements semantically using binder identities and substituted
types, not annotation text. A generic interface parameter appearing in a signature
is not itself a method-local generic parameter or a hidden `Self` occurrence.
Authors may also deliberately restrict an otherwise dispatchable member.

Mixed interfaces remain valid existential types. Their values expose dynamic
members through the packaged witness; concrete members are unavailable through
that forwarded surface. Automatic existential packaging of returned `Self` is
deferred.

### Evidence modes

```compose
fn describe<T>(value: T) -> String where T: Named {
    value.name()
}

fn same<T>(a: T, b: T) -> Bool where T: concrete Named {
    a.same(b)
}
```

An ordinary bound guarantees only dynamic members. A concrete bound requires
type-directed selection of a complete implementation for that applied interface.
The qualifier belongs to each interface term:

```compose
where T: Named + concrete From<Int>
```

Concrete evidence supplies corresponding dynamic evidence without reselecting
the implementation. Generic bodies are checked against declared requirements;
using a concrete member or concrete-requiring callee does not silently strengthen
the public signature.

Existential forwarding never satisfies a concrete bound, even when the interface
currently has no concrete members. The stronger bound expresses static selection
intent and remains meaningful if concrete members are added later. It does not
require `T` to be globally free of erased values: an existential type can have a
full implementation of a different applied interface.

Static dispatch here is a semantic, type-directed selection guarantee. It does
not mandate direct machine-code calls, monomorphization, a compiled backend, or
the absence of dynamic calls inside the selected implementation. Interpreter
evidence passing and eventual compiled lowering remain implementation choices.
Do not introduce `<concrete T>` or a type-wide `T: concrete` shorthand.

### Reserved existential forwarding

Reserve `(existential I<Args>, I<Args>)` for forwarding to the packaged witness.
Reject a competing ordinary implementation for that exact pair. A wrapper can
deliberately provide different behavior, while full implementations of other
applied interfaces for an existential type remain legal. The identity blanket
`From<I<Args>> for I<Args>` remains valid.

Dynamic bounds still require evidence of the interface relationship; an empty
dynamic surface does not let arbitrary types satisfy a bound.

### Declaration bounds and defaults

Support bounds on interface parameters:

```compose
interface Builder<T> where T: concrete From<Int> {
    fn make(self) -> T {
        T::from(1)
    }
}
```

Every implementation and application must establish these well-formedness
requirements. Default bodies may rely on that evidence.

Support method-specific conditions, checking them when the member is called:

```compose
interface Named {
    concrete fn inspect(self) -> String where Self: concrete Debug;
}
```

These requirements do not automatically make Named imply Debug; superinterfaces
remain deferred.

Check defaults once under symbolic `Self`, the interface parameters, full evidence
for the implementation's own contract, and applicable declared conditions.
Instantiate defaults with the selected implementation and evidence. A dynamic
default may call concrete members internally when that evidence proves their
requirements. Such internal calls do not color the default's external signature.

Implementations provide required members or use declared defaults. Overrides
must honor the declared type scheme and cannot strengthen its requirements.
Compare binders alpha-equivalently, including applied interface arguments and
dynamic/concrete evidence requirements. Method visibility follows existing public
interface-contract behavior; implementation documentation remains optional.

## Coherence and conditional proofs

Each source package is one coherence unit. Native declarations also need stable
defining ownership identities, independent of import names and registration order.

For a foreign interface, inspect the implementing type followed by interface
arguments. The first slot whose outer nominal declaration belongs to the package
authorizes implementation, provided no uncovered implementation parameter appears
before that slot. A foreign container does not inherit ownership from its local
element type; no transparent-container exceptions are introduced.

For foreign Convert and locally owned Local:

```compose
impl<T> Convert<T> for Local<T>       // legal
impl<T> Convert<Local<T>> for Vec<T>  // legal: Vec covers preceding T
impl<T> Convert<Local<T>> for T       // illegal: preceding bare T
impl Convert<Vec<Local>> for Int     // illegal: no outer local nominal slot
impl Convert<Local> for Int          // legal
```

Reject overlapping target/applied-interface patterns conservatively. Currently
missing implementations do not establish that conditional bounds are mutually
exclusive. No specialization, priority rule, or override of a blanket exists.

Implementation parameters must be determined by the implementing type or applied
interface. Appearing only in bounds or method bodies is insufficient.

Conditional implementations are general facilities, not conversion intrinsics.
Their obligations preserve the evidence mode. Require finite proofs: active
repeated goals do not prove themselves; continually growing searches have a
resource bound. Distinguish missing implementations, cycles, and exhausted proof
searches in diagnostics. Declared generic evidence is an assumption supplied by
the signature, not a new recursive implementation search.

## Conversion contracts

The library defines:

```compose
interface From<T> {
    concrete fn from(value: T) -> Self;
}

interface Into<T> {
    fn into(self) -> T;
}

impl<T, U> Into<U> for T where U: concrete From<T> {
    fn into(self) -> U {
        U::from(self)
    }
}

impl<T> From<T> for T {
    concrete fn from(value: T) -> Self {
        value
    }
}
```

Implementation examples repeat the concrete classification for clarity; it is
defined by the interface contract and cannot be changed by an override.

Identity conversion preserves ordinary value semantics, including class identity.
It cannot be overridden. Direct Into implementations remain possible only when
they do not overlap the blanket.

Conversions are explicit calls. Expected types may determine their results but
do not insert conversions. From documents an infallible, meaning-preserving,
information-preserving, obvious conversion; these are implementation obligations,
not generally compiler-provable laws.

Conversion does not invalidate bindings or aliases. Class aliases preserve identity
and observe mutations. Native adapters must preserve these semantics and explicitly
document any snapshot/clone strategy. No automatic cloning is introduced by
registration.

## Lookup, inference, and equality

Applied interface arguments are invariant. Carry their complete identities through
bounds, lookup, coherence, checked calls, existential packaging, runtime witnesses,
and tooling; erased runtime type names are insufficient.

Select the member declaration first. Different applications of one declaration
are not overloads: ordinary arguments and expected types determine its arguments.
Do not select interfaces or implementations by registration order. Preserve
inherent-member precedence and imported-interface visibility, including prelude
imports. Different imported interfaces with a conflicting member name require
qualification. The extension coexistence and lookup rules follow
[ADR 0032](adr/0032-core-iterator-extensions-activate-by-default.md).

Support:

```compose
let result: Target = source.into();
Target::from(source);
Into<Target>::into(source);
From<Source>::from(source);             // context determines Self
<Target as From<Source>>::from(source); // fully explicit
```

Integrate with body-wide deferred obligation resolution and constraint precedence.
Unresolved ambiguity requires an annotation or qualification. Generic-body checking
cannot depend on discovering which concrete callers happen to exist.

### Partial equality

The language core defines `PartialEq<Rhs>` with dynamic
`eq(self, other: Rhs) -> Bool`. This does not require Rhs to implement equality.

`left == right` selects `LeftType: PartialEq<RightType>` and calls eq. `!=` negates
the same selected operation; it is not independently overridable. Providing
`A: PartialEq<B>` does not generate `B: PartialEq<A>`. Operators insert no From/Into
conversions and do not depend on lexical imports of PartialEq. Identity remains
the separate `is` operation.

Document symmetry and transitivity where the corresponding implementations exist,
without universal reflexivity. Algebraic laws are implementation obligations.
Float itself remains out of scope; this contract can accommodate IEEE comparisons
later. Defer the stronger same-type Eq contract and other operator families.
Native primitive equality must provide checked witnesses rather than bypassing
the selected contract; classes have no universal structural equality fallback.

## Native registration and execution

Replace the native interface metadata mechanism that requires `dyn RustTrait`.
Use declaration/marker metadata independent of Rust object safety, with explicit
Compose signatures where Rust mapping cannot express the agreed language.

Register an implementation atomically: defining owners, target and applied
interface patterns, generic binders, mode-qualified requirements, member schemes,
and executable adapters/defaults. Reject incomplete or mismatched registration.
Include binders present in interface arguments, not only target arguments.

Runtime representation casts do not automatically publish Compose From/Into
implementations. Register individual native conversion pairs with explicit
executable adapters. Passing a shared handle by value is not unique ownership
of its backing payload; reject unsupported ownership-taking adapters instead of
silently changing alias semantics.

Checked dispatch must record the selected implementation, substitutions, evidence
mode, and symbolic obligations for generic bodies. At calls, instantiate and pass
the required evidence into the body/default. Dynamic forwarding uses the packaged
value's witness; concrete calls use type-selected evidence. Do not reconstruct
generic arguments or select implementations from erased payload names at runtime.
The interpreter may invoke either through callable handles without changing their
selection semantics.

## Diagnostics and documentation

Provide declaration and call-site diagnostics with member/bound labels and fixes:

- Missing concrete marker: identify the Self position, associated/generic member,
  or conditional availability and suggest concrete fn.
- Missing concrete evidence: an ordinary bound "guarantees only its dynamic
  members"; suggest strengthening that particular bound.
- Restricted existential call: identify the erased receiver and restricted
  declaration; suggest preserving its type through a suitable concrete bound.
  Merely marking an enclosing function cannot recover the hidden type.
- Invalid implementation: orphan/coverage failure, unconstrained binder, overlap
  with blanket or reserved forwarding, strengthened signature requirements,
  missing required member, or invalid native adapter registration.
- Unsatisfied interface-application or member conditions, unresolved qualified
  target/application, conflicting declarations, cyclic proof, and proof exhaustion.
- Unsupported deferred features: explicit feature diagnostics rather than silently
  exposing incomplete types.

Warn suppressibly when creating or explicitly using an existential value type with
no dynamic members. Do not warn for declaring its interface or writing generic
bounds. Use an identifiable warning code and a diagnostic policy suppression path.

Do not warn by default when a concrete bound names an interface without concrete
members. Note an optional advisory lint for later; it is outside this milestone.

Completion and hover distinguish dynamic/concrete members and required evidence.
Existential completion exposes the usable dynamic surface; generic completion uses
its declared bounds. Follow ADR 0010: show the interface contract and append optional
implementation documentation when static resolution justifies it. Diagnostics,
hover, and docs must describe semantic static selection without promising compiled
instruction shapes.

## Implementation stages and verification

Each stage should leave the workspace usable. These are integration slices, not
authorization to stop after metadata-only work.

1. **Semantic identities and frontend.** Extend compose-typeinfo with applied
   interface identity, binder-aware Self, member restrictions, evidence-qualified
   bounds, and stable owners. Extend compose-syntax and compose-resolve for generic
   interfaces, their bounds, concrete members/per-bound qualifiers, and qualification
   forms. Validate alpha-equivalent signatures and precise declaration diagnostics.
2. **Coherent evidence and generic checking.** Extend compose-types proof goals,
   substitutions, generic assumptions, conditional templates, overlap/orphan checks,
   reserved forwarding, and finite-proof diagnostics. Preserve body-wide inference
   and recovery. Prove conversions from declared concrete From evidence inside
   generic definitions, not only after instantiation.
3. **Executable dispatch, defaults, and native adapters.** Extend checked call and
   coercion data, compose-eval call frames/witnesses, and compose-library registration
   together. Instantiate defaults and evidence consistently. Replace dyn-based
   compose-macros metadata as needed; paired adapters must actually execute.
4. **Library conversions and prelude.** Define From/Into, the general blanket and
   identity implementation, registered native pairs, and the selected prelude.
   Verify all call forms, ambiguity, alias preservation, and shadowing.
5. **Equality and tooling completion.** Add core PartialEq and lower ==/!= through
   checked witnesses, removing independent class-equality behavior. Finish LSP
   completion/hover, source diagnostics, documentation examples, and error-code docs.

Acceptance cases cover:

- One type implementing several applications of one generic interface; inference,
  qualification, invariant arguments, and genuine member-name ambiguity.
- Mixed interfaces: dynamic calls succeed; concrete existential calls fail;
  ordinary bounds cannot call concrete members; stronger bounds can.
- Entirely dynamic interfaces still reject forwarded evidence for concrete bounds.
- Identity conversion of an existential type through a different full interface
  succeeds; competing self-forwarded implementations fail; weakening evidence
  preserves behavior.
- Same-type Self parameters, nested Self results, associated/generic members, and
  conditional methods require markers with actionable diagnostics.
- Defaults use full implementing evidence internally while remaining callable
  dynamically; interface-parameter/member conditions and overrides are checked.
- Native and source conversions execute with matching metadata, preserve class
  aliases, and reject incomplete or unsupported ownership adapters.
- Blanket overlap, ordered orphan coverage, unconstrained binders, cyclic goals,
  growing proof searches, and generic-body validity without concrete callers.
- Primitive, class, heterogeneous, and existential-forwarded equality; != matches
  negation; reverse direction is not synthesized; unsupported comparisons diagnose
  missing evidence rather than returning arbitrary false.
- Prelude injection in child modules, explicit/local shadowing, and operator identity
  unaffected by an unrelated local declaration named PartialEq.
- Warning/suppression for unusable existential surfaces and no default advisory
  warning for intentionally stronger bounds.

Run focused parser/resolver, checker/proof, registry/macro, evaluator, project, and
LSP tests as each slice changes. At completion run workspace formatting, workspace
checking/testing, existing example checks, and error-code documentation tests.
Add tests at the public semantic and execution boundaries, not tests duplicating
private implementation steps. These checks were run during implementation.

## Induced conflicts with reserved forwarding

Reject a full From<Into<Target>> implementation for Target: its prerequisite evidence
would make the ordinary conversion blanket derive full Into<Target> evidence for
the existential Into<Target> type, conflicting with reserved forwarding. The From
implementation has a distinct source key; its induced Into implementation causes
the conflict. Preserve the blanket rule rather than silently excluding substitutions
or giving one implementation priority.

This is a general implementation-graph coherence condition, not a compiler intrinsic
for the library-owned From/Into names. Reserved pairs prohibit full evidence. Ordinary
conditional templates may be declared, but the combined graph must not admit a full
proof for a reserved pair. Check direct implementations, native registrations, and
conditional or multi-step derivations with shared substitutions for their prerequisites.
Forwarding can prove dynamic prerequisites, never concrete ones.

Keep this separate from conservative ordinary-implementation pattern overlap: the
compiler reservation is not another ordinary blanket candidate, so the standard
Into template is not rejected merely for its broad shape. Revalidate the complete
graph when declarations or native registrations are combined. Adding a prerequisite
implementation can make an otherwise nonoverlapping graph incoherent.

Use bounded symbolic coherence analysis with unification/occurs checks, shared
substitutions, and finite-proof cycle handling. Exhaustion is not proof of safety;
if coherence cannot be established, reject with a distinct diagnostic rather than
accept, discard a blanket application, or switch priorities. Generic bodies may
derive concrete Into from declared concrete From evidence because actual evidence
environments must satisfy these coherence conditions.

Acceptance cases must distinguish:

- From<Person> for Label: legal and supplies Into<Label> for Person.
- From<Into<String>> for Label: legal when Label and String are distinct; its derived
  Into<Label> implementation does not compete with the source's own Into<String>.
- From<Into<Label>> for Label: rejected because its derived full evidence targets
  the reserved pair.
- Conditional and multi-step ways of satisfying the forbidden prerequisite: also
  rejected, including a newly added prerequisite that makes the graph invalid.
- Generic concrete-From-to-concrete-Into proof: valid without a special conversion
  exclusion, with inaccessible reserved substitutions prevented by graph coherence.

## Deferred features

TryFrom/TryInto and enum/Result prerequisites; associated types; superinterfaces
and existential upcasting; stronger Eq; arithmetic/other operator families;
automatic returned-Self packaging; compiled backend/codegen policy; type-wide
concrete shorthand; configurable language-role binding; automatic discovery of
all Rust implementations; making Compose classes implement host Rust traits; and
the optional no-concrete-members advisory lint.

## Decision records and research

- [Native adaptation and scope](adr/0018-compose-interface-semantics-lead-native-adaptation.md)
- [Concrete members and mixed interfaces](adr/0019-interface-members-explicitly-restrict-existential-dispatch.md)
- [Coherence and identity](adr/0020-generic-interface-coherence-and-identity-conversions.md)
- [Dynamic versus concrete bounds](adr/0021-interface-bounds-opt-in-to-concrete-evidence.md)
- [Partial equality](adr/0022-equality-dispatches-through-applied-eq.md)
- [Reserved forwarding](adr/0023-existential-interface-forwarding-is-reserved.md)
- [Async diagnostic prior art](concrete-method-diagnostics-research.md)
- [Equality contracts in other languages](equality-contracts-research.md)

This consolidated document supersedes the recommendations in
[the earlier bounds-options comparison](interface-concrete-bounds-options.md).
