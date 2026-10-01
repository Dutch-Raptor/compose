# Declared modules

From the repository root:

```sh
cargo run -p compose-cli -- check examples/modules/main.cmps
cargo run -p compose-cli -- file examples/modules/main.cmps
```

Output:

```text
count 42
7
```

This package demonstrates both external module layouts (`counter.cmps` and
`messages/mod.cmps`), an inline module, a public re-export, an import alias,
and a descendant accessing its parent's private function. Every declared module
is checked before `main` runs. Modules contain declarations, not executable
top-level statements. An omitted named-function result means `()` in program
checking; lambdas still infer their results.
