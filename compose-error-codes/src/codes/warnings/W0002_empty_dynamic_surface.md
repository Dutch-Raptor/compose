This interface has no dynamic members. An existential value of this interface
cannot call any of its methods; it guarantees only its dynamic members.

Use a generic parameter with a `concrete` bound to call concrete members:

```compose
fn build<T>() -> T where T: concrete From<Int> { T::from(1) }
```

Embedders may suppress this advisory using `World::diagnostic_policy()` and
`DiagnosticPolicy::suppressed_warnings`, with the code `W0002`.
