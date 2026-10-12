# Interfaces, concrete members, and conversions

Interfaces describe an applied contract. `Compare<Int>` and `Compare<String>`
are different contracts, so a class may implement both. An implementation must
provide every required member or inherit the interface's default body.

```compose
interface Named {
    fn name(self) -> String;
    concrete fn same(self, other: Self) -> Bool;
    fn ready(self) -> Bool { self.same(self) }
}
```

`Self` means the implementing type. Mark a member `concrete fn` when its signature
uses `Self` outside its receiver, declares method-local generic parameters, has
extra conditions, or has no receiver. This includes methods returning `Self`.
The compiler diagnoses a missing marker and suggests `concrete fn`.

Concrete members require static dispatch. Other members can be called on an
existential value: `let named: Named = label;` packages the value with its selected
implementation. That value guarantees only its dynamic members, so it can call
`name` and `ready`, but cannot call `same`. The default `ready` body retains its
implementation's access to concrete members and can call `same` internally.

Choose the guarantees separately for each generic bound:

```compose
fn name<T>(value: T) -> String where T: Named { value.name() }
fn same<T>(left: T, right: T) -> Bool where T: concrete Named {
    left.same(right)
}
```

`T: Named` guarantees only dynamic members. `T: concrete Named` requests static
dispatch and access to concrete members, even if the interface currently has
none. There is no default warning for intentionally stronger bounds. A lint for
unnecessary concrete bounds is reserved for later.

Types satisfying a concrete bound can also satisfy the corresponding ordinary
bound. The reverse requires an independent implementation: erasing a value never
preserves access to its original concrete type. An existential does not satisfy
a concrete bound for its own interface, even if that interface has no concrete members.

Interface parameter bounds apply at every type use and implementation:

```compose
interface Builder<T> where T: concrete From<Int> {
    fn make(self) -> T { T::from(1) }
}
```

An override preserves its method's parameter/result types and requirement scheme;
it cannot add stronger conditions. Method conditions use `where` and require
`concrete fn`. Superinterfaces and associated types are not supported yet.

## From and Into

The selected standard library's prelude is available in every module. Explicit
imports and local declarations can shadow it. `From<T>` and `Into<T>` are ordinary
library interfaces:

```compose
class Label { number: Int }
impl From<Int> for Label {
    concrete fn from(value: Int) -> Self { Label { number: value } }
}
let label: Label = 42.into();
```

The standard library supplies identity `From<T> for T` and a blanket `Into<U> for
T where U: concrete From<T>`. Implement `From` to obtain the corresponding `Into`.
Identity conversions preserve class aliases. Conversion does not invalidate the
source binding and is never inserted implicitly.

Use an expected result type or qualification when the destination is ambiguous:

```compose
let a = Label::from(1);
let b: Label = From<Int>::from(2);
let c = <Label as From<Int>>::from(3);
let d = Into<Label>::into(4);
```

Different interface declarations with the same member name are ambiguous.
Inherent members take precedence. Multiple applications of one interface share
one member declaration; arguments and the expected result determine the applied
contract.

## Equality

`left == right` requires the language core's `PartialEq<Right>` implementation for
the left type. `left != right` negates that same `eq` method. A locally declared
interface named `PartialEq` cannot redefine operators.

```compose
impl PartialEq<Int> for Label {
    fn eq(self, other: Int) -> Bool { self.number == other }
}
```

This enables `label == 42`; it does not enable `42 == label`. There are no reverse
implementations, implicit conversions, or structural class comparisons. Int,
Bool, String, and Unit have core same-type equality. `Display` and `PartialEq`
remain available through `Library::empty()` when replacing the standard library;
`From` and `Into` belong to the selected library.

## Coherence, diagnostics, and native adapters

Overlapping implementations are rejected without priority or specialization.
Foreign interface implementations require an outer local nominal type in the
ordered slots `Self`, then interface arguments, with no uncovered type parameter
before it. Ownership is package-wide. A foreign container containing a local
type does not itself count as local.

An existential's implementation of its own applied interface is reserved for
dynamic forwarding. The compiler rejects an implementation graph that could
derive a competing concrete implementation, including indirect paths through
blanket conversions. Cyclic obligations are not finite proofs; exhausted search
has a separate diagnostic.

An existential with no dynamic members emits warning `W0002`. Embedders can
suppress it through `World::diagnostic_policy()` and
`DiagnosticPolicy::suppressed_warnings`. Editor completion follows the dynamic
or concrete surface; hover shows the interface contract and adds implementation
documentation only when static checking selected that implementation.

Rust interfaces use a generated `TraitNameInterface` declaration marker, which
works for traits that cannot form Rust trait objects. Native interface
implementations require an explicitly registered complete set of checked adapters.
Runtime `FromValue`/`IntoValue` casts do not establish source-language interface
implementations.
`Library::register_from_cloned::<Source, Destination>(owner)` explicitly adapts a
Rust `Destination: From<Source>` using a cloned/snapshot input. Unique-move heap
payloads require a different adapter; there is no automatic ownership extraction
or discovery of arbitrary Rust trait implementations.

Enums, Result, TryFrom/TryInto, returned-Self dynamic adapters, and specialization
remain outside this milestone. See the [approved design](interfaces-design.md)
for the full semantics and the [statically checked example](../examples/general_interfaces.cmps).
