# T-0071: Unchecked role conversions on typed IDs carry default names, and consumers misuse them

Status: open

Severity: high. Standards: misuse resistance (rung 3: explicit opt-out); layers and contracts
(typed identifiers).

`FunctionId`, `FieldId`, `AssociatedTypeId`, and `TypeParameterId::from_symbol`
(`compose-typeinfo/src/ids.rs:101, 127, 149, 192`) convert any `SymbolId` without checking its
role; their documentation only says "Prefer the resolver's checked conversion"
(`compose-resolve/src/symbol.rs:185-209`). Consumers bypass the check:

- `compose-types/src/check/declarations.rs:112-116` guesses the role by trying
  `FunctionId::from_symbol(id)` and then `FieldId::from_symbol(id)`.
- `compose-ir/src/emit/hir.rs:1159` falls back to `FieldId::from_symbol(canonical)` when the
  checked conversion returns `None`, masking a defect (also tracked by T-0005).

The newtypes exist so tables for different roles cannot be joined by accident, but the bypass is
the obvious, unmarked constructor.

The same erasure masks a defect in access checks: `check_member_access` converts its generic
`K: SymbolKey` to a raw `SymbolId`, and `.member_public(symbol.symbol()).unwrap_or(true)`
(`compose-types/src/check.rs:540-547`) treats an unregistered member as public. All four callers
(`compose-types/src/body/associated.rs:74`, `body/expressions.rs:164`, `body/members.rs:404, 436`)
pass symbols from declaration state, so `None` is a bookkeeping defect that makes private members
accessible.

Fix sketch: rename to `from_symbol_unchecked` and document what the caller owes; keep a separately
named constructor for fresh allocations; make the HIR emitter fail loudly; replace
`member_public` with `function_public(FunctionId)` and `field_public(FieldId)`, each `expect`ing
registration with an invariant message.
