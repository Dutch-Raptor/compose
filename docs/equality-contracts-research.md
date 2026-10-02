# Equality contracts and floating-point exceptions

Status: primary-source research for the interface design. Recommendations below
are not accepted Compose decisions.

The relevant distinction is between an operation that answers an equality query
and a contract that promises an equivalence relation: reflexivity, symmetry, and
transitivity. An interface name alone does not settle which promise exists.

## Comparison

| Language | Named contract and operator relationship | NaN and type-context caveat |
| --- | --- | --- |
| Rust | `PartialEq<Rhs = Self>` supplies `==` and `!=`; same-type comparisons promise a partial equivalence relation. `Eq: PartialEq<Self>` adds reflexivity through a methodless marker. Laws are implementation obligations, not compiler proofs. [PartialEq](https://doc.rust-lang.org/std/cmp/trait.PartialEq.html), [Eq](https://doc.rust-lang.org/std/cmp/trait.Eq.html). | `f32`/`f64` implement `PartialEq`, not `Eq`, because NaN compares unequal to itself. Operator support therefore does not imply the stronger contract. [Eq](https://doc.rust-lang.org/std/cmp/trait.Eq.html). |
| Kotlin | Ordinary structural `==` uses the null-safe `equals(Any?)` contract; a separate typed overload such as `equals(Foo)` does not control it. `Any.equals` requires reflexivity, symmetry, transitivity, and consistency while relevant state is unchanged. [Equality](https://kotlinlang.org/docs/equality.html), [Any.equals](https://kotlinlang.org/api/core/kotlin-stdlib/kotlin/-any/equals.html). | Operands statically typed as `Float`/`Double`, including nullable forms, use IEEE comparison: NaN is unequal to itself and signed zeros compare equal. Values not statically typed as floating point, such as `Any` operands, use structural equality: NaN equals itself and signed zeros differ. This is a static-type distinction, not simply a different runtime numeric payload. [Equality](https://kotlinlang.org/docs/equality.html#floating-point-numbers-equality). |
| C#/.NET | `==` is an operator with built-in rules or an overload; it is not universally a call to `Equals`. `Double.Equals(Double)` implements `IEquatable<double>`. [Equality operators](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/operators/equality-operators), [Double.Equals](https://learn.microsoft.com/en-us/dotnet/api/system.double.equals). | Floating-point `==` returns false for NaN, while `Double.Equals` returns true for two NaNs. Also, `object`-typed boxed operands use reference equality for `==`; that result must not be confused with numeric comparison or `Equals`. [Equality operators](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/operators/equality-operators), [Double.Equals](https://learn.microsoft.com/en-us/dotnet/api/system.double.equals). |
| Swift | `Equatable` requires a same-`Self` `==` operation and supplies `!=`. Its documentation requires custom conforming types to respect equivalence laws and substitutability. [Equatable](https://developer.apple.com/documentation/swift/equatable). | Floating-point types nevertheless conform to `Equatable`, and NaN compares unequal to itself. Read the floating-point exception alongside the general protocol laws; Swift does not expose Rust's separate `PartialEq`/`Eq` distinction here. [FloatingPoint](https://developer.apple.com/documentation/swift/floatingpoint), [Float.nan](https://developer.apple.com/documentation/swift/float/nan). |

## Heterogeneous comparison

Rust's `PartialEq<Rhs>` does not synthesize the reverse implementation. Symmetry
is required when both directions exist; transitivity is required when the
relevant comparison chain and endpoint implementations exist. Neither direction
nor missing endpoint implementation must automatically exist. Rust also warns
that foreign-type implementations can connect cross-crate comparison chains in
ways that violate these laws.
[PartialEq contract and cross-crate considerations](https://doc.rust-lang.org/std/cmp/trait.PartialEq.html).

For `Eq<Rhs>` with distinct types, the expression `a == a` is not even provided
by that witness alone. Consequently a reflexivity promise needs a same-type
contract or a carefully defined relation over a shared domain; merely adding
`Rhs` to a reflexive interface name does not specify that domain. This is design
analysis of the proposed Compose shape, not a new language rule.

## Recommendations to evaluate

- If Compose should support IEEE NaN equality through the ordinary operator and
  also expose a trustworthy reflexive bound, Rust's split is the clearest model:
  `PartialEq<Rhs>` for operator evidence and a stronger same-type marker for
  reflexivity. Exact names and inheritance remain choices.
- If Compose keeps one `Eq<Rhs>` operation interface, explicitly decide whether
  its promise is partial equality or full equivalence; do not silently promise
  reflexivity and later exempt Float without recording the exception.
- Preserve `!=` as the negation of the selected `==` witness. Keep algebraic-law
  promises separate from compiler enforcement; registration and signature checks
  cannot prove reflexivity or transitivity of arbitrary method bodies.
- Avoid accidentally inheriting Kotlin/C# static-type or boxing changes from a
  native adapter. Define whether erasure forwards the same comparison witness,
  whether the erased type has an independent equality implementation, or whether
  the call is rejected. A runtime representation conversion is insufficient to
  choose the equality contract.
