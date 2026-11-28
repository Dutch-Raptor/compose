# Compose

## Language

**Body snippet**:
A test or documentation fragment interpreted in a function-body context. Its item
declarations are local to that body and follow ordinary local-item rules.
_Avoid_: Script, implicit module, top-level executable code

**Module source**:
Compose source interpreted in module scope, containing static items rather than
executable statements. Tests and documentation use this context explicitly when
demonstrating module behavior.
_Avoid_: Body snippet, script

**Language core**:
The primitives and interfaces defined by Compose itself for its language semantics.
Libraries extend the available types and implement core interfaces.

**Output function**:
A library-provided function that writes the display representations of zero or more
values and returns Unit. `print` and `println` are output functions, not statements
or language intrinsics.
_Avoid_: Print statement, output statement

**Display interface**:
The language-core contract for a value's user-facing output representation. Every
argument to an output function and the message passed to `panic` must implement
Display. Its `display(self) -> String` method produces that representation.
_Avoid_: Debug representation, universal representation

**Display value**:
An existential interface value pairing any Display-implementing value with its
implementation witness. A parameter declared directly as `Display` uses dynamic
dispatch; concrete values are packaged only where Display is expected, while a
generic parameter bounded by Display remains parametric.
_Avoid_: Generic Display parameter, universal value

**Existential coercion**:
The expected-type conversion that packages a concrete value with its coherent
interface implementation witness. The concrete source type remains distinguishable
from the interface type to which the value is adapted.
_Avoid_: Type erasure, implicit cast chain

**Never type**:
The uninhabited bottom type, written `!`. A non-completing expression of this type
can satisfy any expected type without making `!` equal to that type; `!` may also
appear normally as an argument to a generic type.
_Avoid_: Error type, Unit, universal type

**Never-returning callable**:
A callable whose declared or inferred result type is `!`, meaning it has no normally
completing path. A callable that never completes may still declare an ordinary result
type because `!` satisfies that expected result; likewise, a function value returning
`!` satisfies a same-parameter function type with any result type.
_Avoid_: Unit-returning callable, runtime-error return

**Panic function**:
The shadowable, first-class library function with signature `fn(Display) -> !`.
It dynamically dispatches through the Display value and terminates evaluation with
a runtime failure, which the language cannot currently recover from.
_Avoid_: Panic statement, process exit

**Assertion function**:
The library-provided `assert` function that requires a Bool condition, accepts an
optional named message, and normally returns Unit or fails at runtime. The message
cannot be supplied positionally. Assertion helpers such as `assert::eq` and
`assert::ne` are outside this term.
_Avoid_: Assert statement, equality assertion

**Variadic parameter**:
A callable parameter that accepts zero or more positional arguments, each satisfying
the parameter's declared element-type requirement. It is written `...name: Type`,
binds a `Vec<Type>` in a source body, and follows all fixed positional parameters;
native and user-defined functions share this model.
_Avoid_: Built-in varargs, repeated overload

**Optional named parameter**:
A callable parameter that may be omitted or supplied by name but cannot be supplied
positionally. Its default is evaluated for each omitted call in the declaration's
surrounding scope, without access to any parameter of that callable; native functions,
named functions, and closures share this model.
_Avoid_: Optional positional parameter, built-in named argument

**Named argument**:
A call argument matched to one optional named parameter by name. Named arguments follow
all positional arguments and must use known, unique names.
_Avoid_: Keyword override, labeled positional argument

**Body inference**:
Compose's determination of types inside one function using its declared parameter
and return types and the requirements of its body; checking other function bodies
is not a prerequisite.

**Interface declarations**:
The collected interface contracts, dispatch layouts, and coherent implementation
templates available to checking and member discovery. Completed collection may
retain unavailable annotation parts and does not imply error-free declarations.
_Avoid_: Frozen interfaces, validated interfaces

**Return expectation**:
The type required of a returned expression by a Compose function's declaration.
It participates at the return site, under the same precedence as other requirements.

**Constraint precedence**:
Compose's rule that an earlier accepted requirement establishes types for later
requirements; a later conflict does not revise that earlier requirement.

**Generic body validity**:
A Compose generic definition's correctness for every type argument allowed by its
declared bounds, determined independently of whether or how that definition is used.

**Unknown**:
Unavailable type information associated with an originating diagnostic. Known
surrounding structure remains useful; dependent checks carry that cause instead of
reporting the same problem again.

**Blocked requirement**:
A Compose typing requirement whose validity cannot be established because needed
type information is unavailable due to an existing error.

**Error dependency**:
An existing error that prevents a Compose typing requirement from being proved.
Its presence does not prevent independent constraints from determining a related
inference variable's type.

**Branch result**:
The value a Compose conditional branch produces when it completes normally.
A branch that returns from the enclosing function supplies no value to that
conditional's result.

**Partial signature**:
A Compose function's declared parameter and return types with invalid or missing
annotation parts left unavailable. Known parts remain usable by callers; unavailable
parts retain the declaration's originating error rather than creating use-site errors.

**Loop result**:
The value a Compose loop produces when it completes normally. `while` and `for`
produce Unit regardless of iteration count or the values produced by their bodies.

**Class**:
A final, non-null user-defined nominal reference type whose values retain identity
when assigned, passed, or returned. Its instance data is heap allocated, and multiple
bindings may refer to the same instance. Generic class parameters are invariant. A class
body declares fields only; behavior is declared in implementation blocks.
_Avoid_: Object type, reference struct

**Class field**:
A mutable slot stored on a class instance. Code may assign a visible field through any
binding to that instance; the binding's `mut` modifier governs rebinding the local name,
not mutation of the instance. Private fields are accessible within their defining
module and its descendants; fields have no field-level mutability modifier.
_Avoid_: Immutable field, mutable binding

**Lexical item scope**:
The enclosing block in which a class, implementation, or extension declaration exists
and can be named. Such items may be declared in any block, including a function body;
only module-scoped items may be exported. Item declarations are hoisted across their
entire block; `pub` on a block-local item is an error. A local nominal declaration has
one static identity tied to its source declaration, not a new identity per execution.
Local items cannot capture enclosing runtime values or generic parameters; they declare
any generic parameters they use themselves.
_Avoid_: Runtime declaration, module-only item

**Callable-member namespace**:
The shared name lookup for receiver methods and associated functions on a type. Duplicate
names within one provider conflict regardless of receiver shape or parameter types;
across providers, lookup uses inherent priority or requires qualification rather than
argument-based overloading. Fields use a separate namespace, so `value.name` and
`value.name()` may refer to a field and method with the same name. A qualified callable
member may be used as an unbound function value; initial dot syntax does not create a
function value bound to its receiver.
_Avoid_: Overload set, field namespace

**Binding mutability**:
Permission to reassign one local binding. It does not restrict mutation of a referenced
class instance: visible class fields and mutating class methods remain usable through an
immutable binding. Parameter mutability is likewise local and is not part of a callable's
type or a requirement imposed on callers.
_Avoid_: Read-only reference, mutable access capability, const reference

**Home module**:
The module that declares a class and therefore owns its inherent implementations
and private surface, whether declared inline or backed by a source file. Private
members remain accessible to that module and its descendants.
_Avoid_: Parent package, defining scope

**Root module**:
The entry module that anchors one Compose module tree and is named by `root::`.
Its identity comes from the selected entry source; a child function named `main`
does not create another root.
_Avoid_: Crate, implicitly imported directory

**Import alias**:
A distinct name binding introduced by `as` in a Compose import, referring to an
imported symbol without creating a new type or callable declaration. Its defining
site is the alias binding in the import, not the target's defining site.
_Avoid_: Copied declaration, new nominal type

**Compose package**:
A source directory bounded by its `compose.toml`, containing application/example
module trees but no nested packages. A source file belongs to only one package;
references to other packages require an explicit dependency relationship.
_Avoid_: Target, module tree, editor workspace

**Executable target**:
One runnable Compose application, example, or direct-file invocation, with its own
root module and `main` function.
_Avoid_: Package, source file, script mode

**Coherence unit**:
The statically analysed ownership boundary used by the interface orphan rule. A
coherent interface implementation is legal when its coherence unit owns either the
interface, the target type, or an eligible nominal type in an interface argument.
One Compose package is one coherence unit, including all of its modules.
_Avoid_: Home module, import scope

**Inherent implementation**:
The canonical methods owned with a class declaration, even when written in separate
implementation blocks in its home module. An implementation block may be nested and its
members then exist only in that lexical scope. Inherent members are available without an
activation directive. Generic classes may have implementations for concrete constructed
types; overlapping applicable implementations may not contribute the same callable name.
The block has no visibility modifier; each member controls its own visibility.
_Avoid_: Default extension, class extension

**Target self type**:
The type denoted by `Self` within a class, inherent implementation, or extension. It is
the declared class or implementation target and is unavailable outside those contexts.
_Avoid_: Receiver binding, inferred return type

**Extension implementation**:
A named collection of receiver methods and associated functions added to a type outside
its inherent implementation. Its members participate in lookup only where that extension
is active. A declaration implicitly activates itself wherever it is visible: throughout
its block when local, or throughout its defining module when module scoped. Its members
may coexist with inherent members, which win ordinary lookup. A module-scoped extension's
visibility controls whether it can be imported, while each member controls whether
external callers can use that member.
_Avoid_: Extension function, monkey patch

**Clone interface**:
The explicitly implemented interface that produces a documented duplicate of a value.
Implementations should clone deeply where feasible but may preserve shared references;
their documentation states the identity and sharing behavior. Compose has no universal
clone method, and assignment of a class value copies its reference.
_Avoid_: Blanket clone, assignment copy

**Qualified extension access**:
Access to an extension member through the extension's own path, such as
`geometry::RectArea::area(rect)`. It is always available when the extension is nameable
and does not require activation; activation is required for lookup through the target,
such as `rect.area()` or `Rect::square()`.
_Avoid_: Activated lookup, target qualification

**Interface member lookup**:
Participation of a coherently implemented interface's members in dot and target-qualified
lookup after the interface is imported. An inherent callable wins a same-named lookup;
otherwise distinct applicable interface or extension providers with the same name require
qualification. Default and explicit activation have equal lookup priority.
_Avoid_: Global interface method injection, implementation activation

**Extension use**:
A module-scoped `use extension` directive that activates extension members for lookup through
the target type or value. Its operand may be a fully qualified extension path or a local
name introduced by an ordinary import. Activation never introduces a name binding, and
ordinary imports never activate extension members. Activation applies to that
module's ordinary blocks, not automatically to separate child modules.
_Avoid_: Activation import, wildcard implementation, global registration

**Extension use filter**:
An optional inclusion list and concrete target on `use extension` that narrows activation
to named callable members and selected generic target arguments. An invalid selection
rejects the directive as a whole; coexisting providers may require qualified lookup.
_Avoid_: Specialization, implementation definition

**Coherent interface implementation**:
The globally discoverable implementation of an interface for a type. It is legal only
when its coherence unit owns the interface, target type, or an eligible nominal type
in an interface argument, so at most one implementation can apply to a given target
type and fully applied interface combination in the analysed program.
_Avoid_: Inherent interface implementation, activated implementation

**Associated type**:
A type member of a Compose interface whose definition is chosen by the coherent
implementation for a target type and applied interface arguments. Each implementation
assigns it explicitly; the member has no parameters or default definition of its own.
_Avoid_: Interface input parameter, implementation selection argument

**Associated type binding**:
An equality requirement fixing an interface's associated type to a specified type.
An interface value with fixed associated type bindings preserves those type
equalities while hiding its implementing type.
_Avoid_: Interface input argument, runtime type selection

**Associated type projection**:
A Compose type expression denoting an associated type of a target's applied interface,
written `<T as Interface>::Item` or an unambiguous shorthand such as `T::Item`.
_Avoid_: New generic parameter, runtime type lookup

**Iterator**:
A Compose interface value or implementing value representing an advancing sequence
with an associated item type. Its `next` operation returns an optional item, and its
`nth` operation has an overridable default that advances through `next`; returning
`None` does not promise permanent exhaustion.
_Avoid_: Collection, iterable conversion

**Fused iterator adapter**:
A Compose iterator wrapper that permanently stops yielding items after its first
`None`, even if the wrapped iterator could later resume.
_Avoid_: Required iterator guarantee, collection snapshot

**Live vector iterator**:
A Compose iterator retaining the shared vector and a numeric cursor, reading the
element currently at that position when advanced. Structural changes may skip or
repeat elements; construction does not copy the collection.
_Avoid_: Snapshot iterator, mutation-invalidated iterator

**Iterator adapter**:
A Compose iterator wrapping another iterator with a concrete generic type that
preserves the inner iterator type. Generic extension constructors accept concrete
or existential inputs; a completed chain may itself become an interface value.
_Avoid_: Mandatory existential wrapper, erased adapter chain

**Default extension activation**:
Availability of a designated extension's members in a Compose module without an
explicit `use extension` directive. Standard iterator adapters use this facility;
ordinary imports remain distinct, and explicit activation has no priority over defaults.
_Avoid_: Ordinary import, interface implementation

**IntoIterator**:
The Compose interface contract for obtaining an iterator from a value, used by `for`.
Collections obtain cursors and existing iterators use an identity implementation;
conversion does not itself imply ownership transfer.
_Avoid_: Iterator, consuming move

**Newtype pattern**:
Use of an ordinary nominal struct with one field to adapt or distinguish another type.
Because the wrapper belongs to its declaring coherence unit, it can coherently implement
foreign interfaces for a wrapped foreign type. `newtype` is not a separate declaration
or representation category in Compose.
_Avoid_: Transparent newtype, extension-interface implementation

**Implementation witness**:
The runtime identity of the coherent interface implementation carried with an interface
value. Coherent static interface use does not require local witness selection.
_Avoid_: Interface type, extension

**Interface value**:
An existential value pairing a concrete value with its coherent interface implementation
witness. The witness remains part of the value at runtime.
_Avoid_: Implementation value, dynamically typed value

**Explicit conversion**:
A Compose `From` or `Into` call that converts a value to a selected target type.
An expected type may determine that target but does not insert a conversion call.
_Avoid_: Implicit conversion, existential coercion

**Statically restricted interface member**:
A Compose interface member marked `concrete fn`, available with the implementing
type and sufficient implementation evidence and unavailable through an existential
interface value's forwarded dynamic surface.
_Avoid_: Associated function, static method

**Dynamic interface bound**:
A Compose generic requirement written `T: I` that guarantees only the dynamic
members of the applied interface, including through a forwarded existential witness.
_Avoid_: Complete interface contract, concrete type requirement

**Concrete interface bound**:
A Compose generic requirement written `T: concrete I` that guarantees a complete
implementation for that applied interface, including its concrete members.
It requires type-directed selection rather than existential witness forwarding,
including when no concrete members currently exist; `T` may still be an existential
type with a full implementation of another interface.
_Avoid_: Concrete type parameter, specialization requirement

**Resolved interface documentation**:
The documentation shown for an interface method call. It always includes the interface
method contract and, when static dispatch identifies a concrete implementation, appends
that implementation method's optional documentation.
_Avoid_: Replaced interface documentation, mandatory implementation documentation

**Identity comparison**:
The built-in `is` operation that tests whether two class references designate the
same instance. Value equality is separate and supplied through an interface.
_Avoid_: Equality, structural comparison

**Aggregate construction**:
Creation of a class instance by naming all of its fields. It is available wherever
every field in the class is visible; otherwise callers use an inherent constructor.
Generic arguments participate in the language's ordinary whole-expression inference.
Fields may appear in any order, execute left-to-right as written, and use name shorthand.
The instance is allocated only after every initializer completes, so partial instances
and `self` are unavailable during initialization.
_Avoid_: Default constructor, public initializer

**Lambda expression**:
An anonymous, non-recursive callable expression with one concrete structural function
type inferred from its parameters, body, and uses before enclosing body inference
finishes. A lambda does not introduce generic parameters; use a named function when
recursion is required.
_Avoid_: Generic lambda, recursive closure

**Lambda result**:
The single result type determined by a lambda's normally reachable returns and body
tail, or ! when no path completes; unreachable returns do not widen an inferred !.
An empty or discarded normally completing tail produces Unit, and return exits only
the lambda.
_Avoid_: Enclosing function return, unconstrained branch result

**Contextual lambda typing**:
Use of an expected function type from a lambda's annotation, argument position, return
position, or other context to determine its parameter and result types while its body is
checked. Contextual parameter types are available for member lookup inside the body.
_Avoid_: Post-hoc lambda matching, standalone lambda inference

**Lambda inference boundary**:
A lambda's lexical and control-flow boundary within its enclosing body's inference.
Captured types and contextual requirements remain shared, while lambda locals, returns,
breaks, and continues do not escape the lambda.
_Avoid_: Independent lambda inference session, nested function body

**Lambda capture**:
An automatically captured, immutable binding snapshot of an enclosing local or parameter,
taken when the lambda is created using ordinary value semantics. A captured name cannot
be rebound, while identity-preserving class values and box handles still refer to the same
underlying state; use a box when the lambda and outer scope must share mutable state.
Capture lists are not part of the language.
_Avoid_: Mutable capture, shared outer binding, deep-frozen capture, explicit capture list

**Deferred member obligation**:
A member lookup postponed because its receiver type is still being inferred within the
enclosing body. Later accepted requirements may determine the receiver and make the
lookup decidable before body inference finishes.
_Avoid_: Failed member lookup, annotation-required member

**Body obligation resolution**:
Compose's body-wide, progress-driven resolution of deferred typing operations after
ordinary requirements are collected. Every expression participates in the same process;
lambdas do not introduce a separate obligation mechanism or inference pass.
_Avoid_: Lambda obligation pass, eager-only member resolution

**Inference placeholder**:
An `_` anywhere within a local type annotation that supplies no concrete requirement for
that position. Each placeholder is independent and must be resolved by ordinary
inference before the enclosing body finishes; function-item and other portable
declarations remain fully annotated. It is neither `Unknown` nor a wildcard type.
_Avoid_: Unknown type, inferred generic, wildcard

**Checked program**:
A valid-only compiler input that retains one exact module graph and its complete
semantic facts. Recovering analysis reports cannot be converted into a checked
program while any source diagnostic remains.
_Avoid_: Successful report, executable syntax tree

**Generic HIR**:
The typed, structured intermediate representation emitted from a checked program.
It preserves generic parameters and explicit implementation evidence but contains
no unresolved names, inferred types, or implicit call mapping.
_Avoid_: Typed AST, evaluator tree

**Monomorphic MIR**:
The concrete control-flow intermediate representation produced for reachable
function instances. It uses explicit places, values, operations, and terminators
while leaving physical layout to a backend.
_Avoid_: Bytecode, lowered syntax tree

**Source provenance**:
The source location from which an IR item originated. It supports diagnostics and
debugging but does not determine semantic identity or behavior.
_Avoid_: Semantic span, span-keyed type

**Host**:
The program that embeds Compose: the CLI, the language server, the browser
playground, a test, or another application. A host decides where sources, files,
time, and program I/O come from.
_Avoid_: Platform, runtime environment

**World**:
The single boundary through which a host supplies every service Compose needs:
sources and files, the library, program I/O, and time. Compose code reaches no host
service except through it.
_Avoid_: Context, environment, system

**Virtual path**:
A logical, host-independent path naming a source or file within a project. Only the
host maps it to a real location, if there is one.
_Avoid_: OS path, canonical path

**Session**:
One independent compilation context with its own sources and file identities. A host
may run several sessions at once, and dropping one releases everything it owned.
_Avoid_: Global compiler state

## Diagnostics

**Syntax error**:
A mistake in the form of Compose source: the text does not match the grammar. It is
reported where it was found, and the piece it spoils is Unknown to analysis.
_Avoid_: Tree error, parser error

**Liberal shape**:
A form the grammar accepts although the language forbids it, because it has one obvious
reading. It is read like the form it resembles and rejected by validation.
_Avoid_: Lenient syntax, permissive parse

**Validation diagnostic**:
A report that well-formed Compose source is not allowed where it appears or with the
modifiers it carries, found from the source's structure alone. Analysis continues under
the obvious reading.
_Avoid_: Lint, syntax error

**Semantic diagnostic**:
A report of a mistake that only names or types reveal, such as an unresolved name or a
type mismatch.
_Avoid_: Type error, for the whole class
