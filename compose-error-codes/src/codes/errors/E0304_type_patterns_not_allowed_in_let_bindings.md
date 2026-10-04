## E0304: Type patterns are not allowed in `let` bindings

> Successful fences validate syntax only; pattern execution is not supported by the current static checker.

This error occurs when a `let` binding uses a *type pattern*, such as:

```text
let int x = 1;
```

In Compose, **`let` bindings do not perform type checks**. A binding like `let x = value;` simply introduces a name and assigns it a value. 
Writing a type before the binding name is **not** treated as a type annotation.

### Why this is not allowed

Although Compose supports *type patterns* (for example `int x`), those patterns are only meaningful in contexts where **control flow can branch**, such as `match` or `is` expressions. A plain `let` binding has no way to handle the case where the value does *not* match the type, so allowing type patterns there would be misleading.

In other words:

* `let int x = ...` looks like a static type annotation
* but Compose does not use `let` for type checking
* and failed type matches must be handled explicitly

To avoid unexpected runtime errors, type patterns are not allowed in `let` bindings.

### How to fix this

If you simply want to bind a value:

```compose stage(parse)
let x = 1;
```

If you want to **check the type of a value**, use a `match` expression:

```compose stage(parse)
# let value = 1;
match (value) {
    int x => println(x),
    _ => panic("expected an int"),
}
```

Or use an `is` expression:

```compose stage(parse)
# let value = 1;
if (value is int x) {
    println(x);
}
```

### Summary

* `let` bindings introduce names, they do not check types
* `let int x = ...` is **not** a type annotation in Compose
* use `match` or `is` when you need to branch on a value’s type