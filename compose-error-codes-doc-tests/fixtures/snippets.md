These examples exercise the same contracts in rendered Markdown and Rust doctests.

```compose returns(Int)
# let value = 42;
value
```

```compose stage(parse) error(E0007)
let value: Int 42;
```

```compose stage(resolve) error(E0011)
missing;
```

```compose stage(check) recovery upstream(resolve,E0011) error(E0004)
missing; let value = 1; value = 2;
```

```compose stage(check) recovery upstream(parse,E0007)
let value: Int 42; value;
```

```compose example(imports) file(helper.cmps)
pub fn answer() -> Int { 42 }
```

```compose example(imports) entrypoint(main.cmps) module
mod helper; fn main() { println(helper::answer()); }
```

```output example(imports) stdout
```
