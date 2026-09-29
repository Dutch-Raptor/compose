# Compose

## Language

**Language core**:
The primitives and interfaces defined by Compose itself for its language semantics.
Libraries extend the available types and implement core interfaces.

**Body inference**:
Compose's determination of types inside one function using its declared parameter
and return types and the requirements of its body; checking other function bodies
is not a prerequisite.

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
not mutation of the instance. Class fields have no field-level mutability modifier.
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
The shared name lookup for receiver methods and associated functions on a type. Callable
members do not overload: two visible callables with the same name conflict regardless of
receiver shape or parameter types. Fields use a separate namespace, so `value.name` and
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
and private surface. A source file is one module in the initial module model.
_Avoid_: Parent package, defining scope

**Coherence unit**:
The statically analysed ownership boundary used by the interface orphan rule. A
coherent interface implementation is legal when its coherence unit owns either the
interface or the target type. Initially one module/file is one coherence unit; a
future package or crate may contain several modules in one coherence unit.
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
its block when local, or throughout its defining file when module scoped. An extension
declaration is invalid if one of its contributed names conflicts with an inherent member
of the target type. A module-scoped extension's visibility controls whether it can be
imported, while each member controls whether external callers can use that member.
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
otherwise a conflicting active extension prevents that extension's activation. Qualified
access through the interface remains available independently.
_Avoid_: Global interface method injection, implementation activation

**Extension use**:
A file-scoped `use extension` directive that activates extension members for lookup through
the target type or value. Its operand may be a fully qualified extension path or a local
name introduced by an ordinary import. Activation never introduces a name binding, and
ordinary imports never activate extension members.
_Avoid_: Activation import, wildcard implementation, global registration

**Extension use filter**:
An optional inclusion list and concrete target on `use extension` that narrows activation
to named callable members and selected generic target arguments. Full activation is atomic:
any conflict rejects it rather than silently activating a non-conflicting subset.
_Avoid_: Specialization, implementation definition

**Coherent interface implementation**:
The globally discoverable implementation of an interface for a type. It is legal only
when its coherence unit owns the interface or the type, so at most one implementation
can apply to a given interface/type combination in the analysed program.
_Avoid_: Inherent interface implementation, activated implementation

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
