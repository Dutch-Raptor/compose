# Declared modules

From the repository root:

```sh
cargo run -p compose-cli -- check examples/modules/main.cmps
```

This package demonstrates both external module layouts (`counting.cmps` and
`messaging/mod.cmps`), an inline module, a public re-export, an import alias,
and a descendant accessing its parent's private function. Every declared module
is checked as one program. Modules contain declarations, not executable
top-level statements. An omitted named-function result means `()` in program
checking; lambdas still infer their results.

When typed-IR execution is restored, `main` will print `count 42` followed by `7`.
