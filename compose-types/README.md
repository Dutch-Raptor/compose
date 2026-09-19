# Compose body typing

`compose-types` checks one function body using resolved identities and ordered
typing operations. It has no parser or AST dependency in its inference API.
The [static typing specification](../docs/static-typing-spec.md) defines the
language behavior and acceptance cases.

```rust
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::{FileId, Span};
use compose_types::{Origin, OriginKind, Signature, Ty, Type, TypeResolver};

let file = FileId::fake("example.cmps");
let source = |id, range, kind| Origin::new(ExprId::new(id), Span::fake(file, range), kind);
let new_symbol = SymbolId::new(1).expect("nonzero symbol");
let item_parameter = SymbolId::new(2).expect("nonzero symbol");

// fn foo() -> Vec<Int> { Vec::new() }
let foo = Signature::new(vec![], vec![], Ty::vector(Ty::Int));
let mut body = TypeResolver::for_function(&foo);
body.declare(new_symbol, Signature::new(
    vec![item_parameter], vec![], Ty::vector(Ty::Param(item_parameter)),
));
let constructor = body.reference(new_symbol, &source(1, 23..31, OriginKind::Definition));
let vector = body.call(&constructor, &[], &source(2, 23..33, OriginKind::Call));
body.check_return(&vector, source(3, 23..33, OriginKind::Return));

let result = body.finish();
assert!(result.is_valid());
assert_eq!(result.expression_types[&ExprId::new(2)], Type::Vec(Box::new(Type::Int)));
```

## Producer contract

- Supply declared signatures and `compose_resolve::{SymbolId, ExprId}` identities.
  Register callable signatures with `declare`, and monomorphic locals with
  `bind_symbol`. `reference` instantiates generic declarations per reference;
  referencing a local shares its existing inference variables.
- Submit operations in semantic source order, checking operands before their
  containing operation and siblings left to right. `fresh` supplies an annotation
  origin; `equal` supplies expected/actual roles and the failing operation's origin.
  Returns are ordinary equalities at their source positions.
- Equality and return checks borrow their input types. Calls borrow the callee,
  an argument slice, and their enclosing origin. Operations that retain a value
  or source requirement still take ownership, such as `bind_symbol`, `fresh`,
  and the origin supplied to `equal`.
- Use `call` for already selected callables. Each argument is its own transaction.
  There is no method lookup, overload resolution, import selection, or AST lowering.
- Check branch bodies, then supply their `Completion` to `if_expression`.
  Value-producing arms emit ordinary equality constraints with branch provenance.
  Returning arms have `NoNormalValue`; an absent else requires `()`.
  A producer represents a semicolon-discarded block's result as `Ty::Unit`.
- Use `record_expression`/`record_completion` for expressions that should appear
  in output; calls, references, and conditionals record themselves. Register function
  parameters as local bindings when their resolved symbols are available.

`Ty::Param` is a rigid declared parameter. `Ty::Var` is body-local inference state.
`Ty::Unknown` is an error-associated unavailable type. Inference variables and
Unknown tokens cannot be transferred to another body. Fully declared signatures
contain neither; violating these API invariants panics. Source type errors are
returned as structured diagnostics.

## Inference, errors, and output

An equality is atomic: a concrete mismatch or occurs-check failure discards all
tentative inference from that equality. A blocked equality retains information
from independently known components. Earlier accepted equalities remain intact.
Transactions currently snapshot variable state for simplicity; this can later be
replaced by an undo log without changing the public behavior.

Unknown comparisons propagate diagnostic dependencies, leaving inference slots
open to later information. Partial structures retain their known components.
Finalization reports one annotation request per originating definition with
unaccounted-for holes, preserving the distinct identities of those holes.

`finish` always returns `TypingResult`: expression and binding type tables,
non-completing expression IDs, and structured diagnostics. Output `Type` contains
no live inference variables. `is_valid` distinguishes successful checking from
partial results; downstream IR can consume either, while executable compilation
requires validity. Typed IR construction remains outside this crate.

Diagnostics expose their primary origin, structural path, ordered supporting
origins, and a `DiagnosticPayload` enum. Each payload requires exactly the data
its variant needs: compared types for mismatch/infinite-type errors, a callee
type for non-callable errors, counts for arity errors, or an unresolved-hole count.
Use `diagnostic.kind()` for classification, or match `diagnostic.payload` for its
data; there are no optional expected/actual fields to validate. `Unknown::causes` contains opaque
`DiagnosticId`s: follow a cause with `result.diagnostics[id]`. Use `.iter()` or
`.as_slice()` to inspect diagnostics in emission order. IDs cannot be used with
another body's collection. `to_source_diagnostic` is the presentation adapter;
it does not filter errors or decide solver behavior.

## Tests

Run `cargo test -p compose-types`. The public API is the AST-free fixture builder:
create IDs, attach distinct ranges using `Span::fake`, and submit a short sequence
of operations. `tests/inference.rs` covers inference, transactional failure,
generic signatures, branch joining, completion, partial recovery, completeness,
and provenance. `tests/diagnostics.rs` additionally renders source labels and
annotation advice through the existing diagnostic renderer. Its fixture helper
accepts named source ranges such as `[[constructor:Vec::new()]]` and
`[[bad:true]]`, strips the markers, and allocates expression IDs using the
resolver's `ExprIdTable`. Tests supply origins and assert labels by marker name,
without manually calculating byte ranges or expression IDs.

Internally, variable, origin, and diagnostic stores use distinct ID types with
typed indexing. Only the storage module converts IDs to offsets. Source-order
precedence is carried by `OriginId`; integer expression IDs never decide blame.
Counts and positional argument/branch indices remain documented `usize` values.

AST/CLI integration, typed IR lowering, interfaces, numeric families, user-defined
types, and extension discovery are later milestones. The existing CLI still
targets the removed predecessor API and is outside this crate's validation scope.
