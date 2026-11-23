# Playground examples

The website's playground offers these programs in its example picker, in the
order and with the titles listed in `web/src/playground/examples.ts`. The first
one opens when a visitor arrives without a shared program.

- **Features** check without errors: `tour`, `inference`, `interfaces`,
  `functions`, and `generics`.
- **Mistakes** show diagnostics on purpose, and their comments describe each
  one: `type-errors`, `syntax-errors`, and `interface-errors`.

The playground's browser tests expect each example's exact error and warning
counts, so update `web/tests/playground.spec.ts` when an example, or the
compiler's diagnostics for it, changes. Check one from the repository root with:

```console
cargo run -p compose-cli -- check examples/playground/type-errors.cmps
```
