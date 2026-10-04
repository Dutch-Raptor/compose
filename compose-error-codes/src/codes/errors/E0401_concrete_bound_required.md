## E0401: This operation requires a concrete interface bound

An ordinary interface bound provides access only to dynamic members. Add
`concrete` to also access concrete members.

For example, this function's bound does not grant the access needed by its
body:

```compose stage(check) error(E0401)
fn convert<T, U>(value: T) -> U where U: From<T> {
    U::from(value)
}
```

Strengthen the existing bound:

```compose stage(check)
fn convert<T, U>(value: T) -> U where U: concrete From<T> {
    U::from(value)
}
```

The diagnostic offers this change as a fix. Editors supporting Compose's
language server can apply it as a quick fix.

### What `concrete` means in Compose

An interface can contain both ordinary `fn` members and `concrete fn` members.
The latter require **static dispatch**: the implementation must be selected
using the concrete implementing type, rather than through an interface's
type-erased dynamic members.

The qualifier on a generic bound states what the function requires from callers:

- `T: Interface` guarantees only the interface's dynamic members. Type-erased
  interface values can satisfy this bound.
- `T: concrete Interface` requires static dispatch for this interface and grants
  access to both its dynamic and concrete members.

A concrete bound still allows a generic function to accept different implementing
types. It does not name one fixed type or require a separate function declaration
for every type. It guarantees that the implementation can be selected
statically for each use.

An ordinary bound does not prove that a concrete implementation is absent. It
simply does not guarantee concrete access inside the generic function. The body
must work using the guarantees declared by its bounds.

### Strengthen only the interface bound that needs it

Each qualifier applies to the following applied interface:

```compose stage(check)
fn convert<T, U>(value: T) -> U
where U: Display + concrete From<T> {
    let converted = U::from(value);
    println(converted.display());
    converted
}
```

Here `Display` remains an ordinary bound and permits the `display()` call.
`From<T>` grants access to concrete members for the conversion.
Different applications, such as `From<Int>` and `From<String>`, have separate
guarantees; strengthening one does not strengthen the other.

### Type erasure and callers

Strengthening a bound also strengthens the requirement on callers. A type-erased
interface value guarantees only its dynamic members; it cannot recover its
original concrete implementation to satisfy a concrete bound for that interface.
Preserve the original implementing type through a generic parameter when concrete
access is needed.

`concrete` describes dispatch and access to interface members. It does not mean
mutable, owned, non-null, or evaluated at compile time. A concrete bound requires
static dispatch even if the interface currently has no concrete members.
