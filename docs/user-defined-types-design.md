# User-defined classes and extensions

Status: accepted design; implementation pending.

Module-system follow-up: the [LSP completion plan](lsp-completion-plan.md) and
[ADR 0017](adr/0017-package-coherence-and-module-privacy.md) refine this design
with package-level interface coherence, descendant access to module-private
fields/methods, and logical-module explicit extension activation. Those accepted
rules supersede the older file-as-module assumptions below.

This document consolidates the accepted language design for Compose's first
source-defined nominal types. The first implementation adds reference-type classes,
inherent implementations, and method extensions. Structs and general interfaces follow
later, but the coherence and lookup rules they will rely on are recorded here.

## Initial scope

The initial feature includes:

- final, non-null, garbage-collected `class` types;
- generic classes with invariant parameters;
- private-by-default fields and methods with explicit `pub` visibility;
- aggregate class literals;
- separate inherent `impl` blocks;
- named extension blocks with explicit cross-module activation;
- identity comparison through `is` and `is not`.

It does not include inheritance, destructuring, default field values, partial literals,
associated constants, static fields, finalizers, bound method values, structs, ownership,
references, or specialization.

## Class declarations and identity

Class bodies contain fields only:

```compose
pub class Rect {
    pub height: Int,
    pub width: Int,
}
```

Every class declaration has a nominal identity. Declarations with identical names and
fields remain different types. A class value is a reference to a heap instance; assigning,
passing, or returning it copies that reference. Classes are final and never null. Generic
class parameters are invariant.

Empty classes are valid and each construction has distinct identity. Recursive and
mutually recursive class declarations are valid because class fields store references.
Construction still requires a real value for every field, so recursion introduces no
implicit null or uninitialized state.

`is` and `is not` compare instance identity. `==` is supplied by a future coherent
equality interface and never implicitly means identity or structural equality.

## Declaration scope

Classes, inherent implementations, and extensions may be declared in any lexical block.
They are hoisted across that block and have one static declaration identity regardless of
how often control enters the block. Only module-level items may be `pub`; applying `pub`
to a local item is an error.

Local items cannot capture enclosing runtime values or generic parameters. They may refer
to module items and generics they declare themselves.

The initial module is one source file. A class's home module owns its private surface and
is the only module allowed to define inherent implementations for it. A nested inherent
implementation is visible only in its lexical scope.

## Construction and fields

A class literal is legal wherever every field is visible. Code in the home module can
therefore construct any class directly; external code can do so only when every field is
public. One private field closes external aggregate construction, leaving public inherent
constructors as the external creation path.

```compose
let rect = Rect {
    width: calculate_width(),
    height,
};
```

Field order is arbitrary, a bare name is shorthand for `name: name`, and initializer
expressions execute left-to-right as written. Missing, duplicate, and unknown fields are
errors. Every initializer completes before the instance is allocated, so no partial
instance or `self` is observable during construction.

Generic arguments use Compose's normal inference. Field expressions, expected return
types, annotations, calls, operators, and later constraints all participate according to
the existing precedence rules. Unresolved parameters require an annotation; they are not
defaulted.

All class fields are writable by code that can see them. Fields have no `mut` modifier.

## Binding reassignment and object mutation

`let` fixes a local binding and `let mut` permits rebinding it:

```compose
let rect = Rect { height: 2, width: 3 };
rect.width = 4;       // valid: mutates the instance
rect = another_rect;  // error: reassigns the binding
```

Values are not made immutable by their bindings. Methods may mutate visible fields
through `self` without `mut self`. A `mut` parameter, `mut self`, or mutable closure
capture permits reassignment of that local name only. It creates no caller requirement,
does not participate in function type identity, and cannot reassign a caller's binding.

Future value-type struct mutation is deliberately unresolved. If it needs in-place
mutation, Compose will design an explicit reference system rather than reuse class
binding rules.

## Inherent implementations

Behavior is defined separately:

```compose
impl Rect {
    pub fn new(height: Int, width: Int) -> Self {
        Self { height, width }
    }

    pub fn area(self) -> Int {
        self.width * self.height
    }
}
```

An inherent block has no visibility modifier; each member controls its own visibility.
Multiple visible inherent blocks merge. Callable members do not overload, so two
applicable callables with the same name are an error regardless of their parameters or
receiver shape. Fields occupy a separate namespace, allowing `value.width` and
`value.width()` to coexist.

`Self` denotes the target type within a class, inherent implementation, or extension.
Receiver methods and associated functions share the callable-member namespace. Qualified
receiver methods are unbound function values, such as `Rect::area`; initial dot syntax
does not create a receiver-bound function value.

Generic implementations may target all constructed instances or a concrete instance:

```compose
impl<T> Box<T> { /* general members */ }
impl Box<Int> { /* Int-only members */ }
```

Every implementation parameter must connect to the implementation header. The target type is an
anchor for inherent and interface implementations; the implemented interface is also an anchor
for interface implementations. Predicates connect parameters transitively by the same rule used
for extensions.

Concrete implementations may add distinct names. Overlapping applicable implementations
may not contribute the same callable name. Specialization and most-specific selection are
deferred.

## Extensions

An extension is a named set of receiver methods and associated functions:

```compose
pub extension RectTools for Rect {
    pub fn perimeter(self) -> Int {
        self.width * 2 + self.height * 2
    }

    pub fn square(size: Int) -> Rect {
        Rect { height: size, width: size }
    }
}
```

Declaration-wide generic parameters bind after the `extension` keyword. Use them when the
target type or several members share the parameter:

```compose
pub extension<T> VecFallback for Vec<T> {
    pub fn fallback(self, value: T) -> T {
        value
    }
}
```

Extension parameters follow the implementation rule, with the target type as their direct
anchor. A parameter is connected when it appears in the target or in a predicate with a parameter
that is already connected.
Predicate connections are transitive, so this extension constrains both `U` and `V`:

```compose
pub extension<T, U, V> Related for Foo<T>
where
    U: From<T>,
    V: From<U>,
{
    // ...
}
```

A predicate containing only parameters disconnected from the target does not constrain them.
Member signatures and bodies do not create connections. Move a disconnected parameter onto the
generic function that uses it.

A parameter used by only one member belongs to that generic function instead:

```compose
pub extension StringParse for String {
    pub fn parse<T>(self) -> T
    where
        T: concrete FromStr,
    {
        T::from_str(self)
    }
}

let value: Int = "4".parse();
```

The expected result type selects `T` in this example. Without enough receiver, argument, or
expected-result information to determine the generic arguments, the call remains ambiguous.

Extensions can use only members visible from their defining module and receive no special
access to their target. The extension's visibility controls whether other modules can
name and activate it; each member's visibility controls external use. Private helpers are
allowed. Extensions add no storage and cannot implement interfaces.

Qualified access is always deterministic and requires no activation:

```compose
RectTools::perimeter(rect);
RectTools::square(4);
```

An extension declaration is implicitly active wherever it is visible: throughout its
block when local and throughout its defining file when module scoped. Other files use a
file-scoped activation directive:

```compose
use extension geometry::RectTools;

rect.perimeter();
Rect::square(4);
```

`use extension` does not import a name. It accepts either a fully qualified path or a
local name already made available by an ordinary import, including an alias.

Selective activation uses an inclusion list:

```compose
use extension geometry::RectTools::{perimeter, square};
use extension collections::PairTools::{swap} for Pair<Int>;
```

Omitted members remain accessible through qualification. Inclusion lists are stable when
libraries add members. Directive validation is atomic: unknown, repeated, or inaccessible
selected names reject the entire use. Coexisting providers are resolved at lookup under
[ADR 0032](adr/0032-core-iterator-extensions-activate-by-default.md).

In the defining file, an explicit selective `use extension RectTools::{...}` replaces
the module-scoped extension's implicit full activation. Local extensions remain fully
active in their blocks.

An extension may contribute a callable name also supplied by an inherent member. The
applicable inherent member wins ordinary lookup, while qualified extension access remains
available. Without an inherent member, distinct applicable interface/extension providers
with the same name make lookup ambiguous and require qualification. Default and explicit
activation have equal priority; declaration, import, and activation order never select a
winner. These rules also apply when a nested inherent implementation adds the member.

## Future interface coherence and lookup

Compose will have one category of coherent interface implementation:

```compose
impl Display for Rect { /* ... */ }
```

An implementation is legal when its statically analysed coherence unit owns the target
type or interface. The initial unit is one module/file; a future package or crate may make
several modules one unit. At most one coherent implementation may apply to a type/interface
pair in the analysed program. There are no extension-interface implementations or locally
selected witnesses. A future one-field struct wrapper provides foreign/foreign adaptation
through the ordinary orphan rule.

An interface must be imported before its coherently implemented members participate in
dot or target-qualified lookup. Inherent callables win over same-named interface members;
interface qualification remains available. A distinct applicable extension with the same
name requires qualification when ordinary lookup would be ambiguous. These rules apply
to receiver and associated functions, following ADR 0032.

An interface-qualified associated call such as `Default::default()` relies on ordinary
expected-type inference to select `Self`. If no context determines the type, the call is
ambiguous and requires an annotation.

Interface values are existential pairs of a concrete value and its coherent implementation
witness. Detailed interface-value syntax and value-type behavior are deferred with the
general interface milestone.

## Clone and documentation

Compose provides no blanket clone method. Assignment of a class value aliases the same
instance. A type receives `clone()` only by coherently implementing the future `Clone`
interface. Implementations should clone deeply where feasible but may intentionally share
references, and should document their identity and sharing behavior. Documentation is
optional and the language cannot prove cloning depth.

Tooling always presents the interface method contract. When static dispatch identifies a
concrete implementation, its optional method documentation is appended. Generic code and
erased interface values show only documentation justified by their static information.

## Implementation sequence

1. Remove mutable-place requirements from structural callable types, checker calls, native
   metadata, and runtime receiver dispatch. Preserve `mut` solely when creating a local
   binding that may be reassigned.
2. Add syntax and AST nodes for classes, class literals, inherent implementations,
   extensions, and `use extension`, including local declarations and member selections.
3. Extend resolution and the shared declaration registry with source-owned nominal class
   identities, fields, callable members, scopes, visibility, generic targets, and home
   modules.
4. Check generic class bodies, construction, field access and assignment, `Self`, inherent
   member lookup, concrete-target applicability, and unbound member function values.
5. Add a GC-traced runtime class representation with declaration identity, field storage,
   allocation after initializer evaluation, field access, assignment, and identity tests.
6. Add named extension definitions, qualified dispatch, implicit defining-scope activation,
   file-level uses, subset and target filters, and deterministic conflict diagnostics.
7. Expose declarations and composed documentation through CLI diagnostics and LSP features.
8. Add coherent interfaces, orphan checking, interface values, operators, and struct-wrapper
   adaptation as later milestones using the lookup boundaries above.

Each stage should add source-level checker and evaluator tests for its user-visible
behavior while preserving partial-type recovery and independent generic-body checking.

## Acceptance examples

The initial class and extension milestone is complete when tests demonstrate:

- nominal distinction, aliasing, non-null identity, empty classes, and recursive types;
- generic construction inference and diagnostics for unresolved arguments;
- public and private literal construction, field reads, and field writes through `let`;
- local binding reassignment only through `let mut`;
- separate, local, multiple, generic, and concrete-target inherent blocks;
- callable duplicate detection without field/method name collisions;
- qualified, implicit, full, selective, generic-targeted, and aliased extension activation;
- coexistence with inherent, extension, and visible interface members, inherent lookup
  priority, and use-site ambiguity requiring qualification;
- source-order initializer evaluation and allocation only after successful initialization;
- runtime identity and GC tracing, including cycles formed after construction;
- qualified methods as unbound function values and no initial bound-method extraction.

The accepted decisions are also recorded in the project glossary and ADRs 0005 through
0010.
