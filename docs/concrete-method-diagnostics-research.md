# Diagnostics for methods that require a preserved implementing type

Status: research and recommendations, not an additional semantic decision. The
member-level `concrete fn` design is retained in
[the interface design](interfaces-design.md#mixed-interfaces-and-concrete-members).

## Primary-source precedents

Rust E0728 diagnoses an `await` expression outside an async function or block. Its
examples fix the enclosing execution context with `async fn` or an async block.
The diagnostic connects the rejected operation to the missing context.
[Rust E0728](https://doc.rust-lang.org/stable/error_codes/E0728.html).

Microsoft's CS4032 and CS4033 likewise identify `await` inside a non-async method.
Their remedies include adding `async` and changing the return type to `Task<T>` or
`Task`, respectively. The documentation explains that the modifier permits the
compiler to generate suspension/resumption machinery. This is useful precedent
for a diagnostic that states both the restriction and the actual repair.
[Microsoft async/await diagnostics](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/compiler-messages/async-await-errors#await-expression-requirements).

Rust distinguishes a dyn-compatible trait from its explicitly non-dispatchable
members. A member-level `where Self: Sized` restriction permits methods returning
`Self`, accepting nonreceiver `Self`, or taking type parameters to coexist with a
trait object, but those methods cannot be invoked through that object. A
trait-level `Self: Sized` restriction instead prevents creating the trait object.
[Rust Reference: dyn compatibility](https://doc.rust-lang.org/reference/items/traits.html#dyn-compatibility).

## Where the async analogy stops

The following is design analysis, not a claim that Compose follows Rust's sizing
or async rules. An async modifier changes the containing execution context.
Marking a containing function `concrete` would not recover the implementing type
hidden inside an existential argument. A member-level restriction describes
which receiver evidence is required; it does not grant that evidence to callers.

For an attempted restricted call on `value: Interface`, the useful remedy is to
preserve the input type before erasure: use a concrete parameter type or a generic
parameter `T` with `where T: Interface`. For two nonreceiver/receiver `Self`
positions, both values must share that same `T`; two independently packaged
interface values do not establish this equality. This follows the current
[Compose design's preserved-type requirement](interfaces-design.md), rather than
introducing casts or runtime type comparison.

## Actionable diagnostic recommendations

- At an invalid declaration, identify the signature position that requires a
  preserved `Self`, explain why existential dispatch lacks it, and suggest only
  the restriction syntax ultimately chosen for the milestone.
- At an invalid existential call, label the receiver's erased type and the
  restricted declaration. Suggest preserving the type through a concrete
  parameter or `T: Interface`; never suggest marking the caller `concrete` as a
  sufficient repair.
- For a same-implementing-type operation, explain that two values of the same
  interface type may hide different implementing types. Show a shared generic
  binder rather than two independent interface parameters.
- If a mixed interface retains a dynamic subset, diagnose separately whether its
  existential type can satisfy a generic bound promising the complete interface.
  Such a bound might make restricted methods callable in the generic body. The
  bound-satisfaction policy remains unresolved; allowing the existential object
  while denying a restricted call does not by itself resolve that mismatch.

Rust avoids this particular mismatch using `Self: Sized` method requirements:
the requirement is not satisfied by an unsized trait object, even in a generic
body accepting it. Compose has not adopted that mechanism and should not claim
the same guarantee merely from adopting similar diagnostic wording.
[Rust Reference: non-dispatchable members](https://doc.rust-lang.org/reference/items/traits.html#dyn-compatibility).
