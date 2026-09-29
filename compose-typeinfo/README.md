# Shared type definitions

This crate describes types and declarations without depending on the resolver,
checker, runtime values, or evaluator. Builtin declarations and future source
declarations share the same schema.

`TypeExpr<V, E>` contains core primitives, nominal applications, structural function
types, rigid generic parameters, inference variables, and unavailable leaves.
Consumers choose variable and error payloads appropriate to their phase. Use
`Infallible` where a phase cannot contain a live variable or error. Function
signatures use `FunctionSignature<T, P>`, preserving their type phase, generic
binder metadata, and parameter names. Parameter labels aid diagnostics but do not
participate in structural function type compatibility. Source binding mutability
is body-local and is not part of this shared type representation.

Allocate a `TypeName` once per declaration and clone it for references. Two calls
to `TypeName::new("Widget")` create distinct nominal types, regardless of their
fields. Native macros retain an identity for the lifetime of the process.
`TypeDefinition` describes native, struct, and enum definitions, with generic
parameters and member signatures. These descriptions do not implement source
struct/enum checking or shared runtime dispatch yet.

`Library::define_native_type` and `Library::define_native_function` publish native
runtime bindings together with their checked metadata. Supply the library through
`World`. For checked-only declaration producers, `TypeInfoRegistry` also accepts
definitions and signatures directly. Registration is fallible and atomic: invalid
metadata never replaces the previous valid registry. Use `TypeInfoBuilder` to add
mutually recursive declarations in any order and call `finish` once to validate
generic scopes, nominal identities and arities, fields, variants, method receivers,
and export collisions. The resulting registry exposes read-only queries. Its
optional vector identity is the temporary contract for collection literals and
Vec-only for-loops.

Builtin macros infer straightforward Rust signatures. For a boxed implementation
whose Compose type is generic, declare the language signature explicitly:

```ignore
#[func(signature = "<Item>(Vec<Item>, Item) -> ()")]
fn push(&mut self, vm: &mut dyn Vm, value: Value) -> StrResult<()> { /* ... */ }
```

For native methods, the receiver is the first declared parameter. Whether the Rust
adapter borrows its implementation mutably is recorded on the method definition,
not on its structural Compose function type. Method parameter labels come from the
Rust argument names. The macro checks positional arity and generic binder syntax.
Unsupported Rust mappings fail expansion. Use `#[func(runtime_only)]` for
deliberately deferred APIs, such as public iterator methods; these have no checked
signature.

Core Int and String literal typing is temporary. Library-defined construction
from literals and per-category defaults, interfaces, Float, and runtime type
enforcement remain later work.
