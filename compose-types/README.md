# Compose static typing

`compose-types` exposes both an AST-independent body solver and a source-file
checking pipeline. `check_file(&dyn World)` collects declarations, checks bodies
independently, and returns partial type tables plus structured errors. It performs
no terminal output or execution. The inference API remains independent of AST
lowering.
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
  The solver performs no method lookup, overload resolution, import selection,
  or AST lowering; the file adapter supplies resolved builtins and operations.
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

Each known type component retains its first establishment. Copying that fact or
checking a compatible requirement reuses its origin; unresolved aliases add no
establishment. Transaction rollback includes this provenance. A conflict stops at
the first incompatible component and explains the required fact's establishment,
falling back to the supplied fact when the required type was not inferred.

Diagnostics expose their primary origin, structural path, at most one
`InferenceEvidence`, and a `DiagnosticPayload` enum. Declaration requirements and
call sites are separate structured context: return inference can point to the
return annotation, and incorrect arguments can label the function or method name.
Each payload requires exactly the data
its variant needs: compared types for mismatch/infinite-type errors, a callee
type for non-callable errors, counts for arity errors, or an unresolved-hole count.
Use `diagnostic.kind()` for classification, or match `diagnostic.payload` for its
data; there are no optional expected/actual fields to validate. `Unknown::causes` contains opaque
`DiagnosticId`s. Follow local causes with `result.diagnostics[id]`, or use
`FileCheckResult::diagnostics` for file-wide lookup, including declaration errors
imported into multiple bodies. `TypingResult::external_errors` identifies those
imported causes. An imported error makes a body invalid without re-emitting it.
Use `.iter()` or `.as_slice()` to inspect body diagnostics in emission order. IDs
cannot index an unrelated body's collection. `to_source_diagnostic` is the presentation adapter;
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

## Source checking and CLI

`FileCheckResult` retains the expression-ID table, name-resolution output,
portable `DeclaredSignature`s, builtin member resolutions, per-body `TypingResult`s,
and a file-wide diagnostic table. `DeclaredType::Error` refers to an existing
error without transferring live inference variables between bodies. Only the
invalid annotation leaf becomes unavailable; surrounding `Vec`/`Fn` structure
and valid sibling annotations survive.

The adapter collects all named function signatures first, including nested
items, then walks each body in source order. Nested items cannot capture locals
or generic parameters. Malformed bodies are skipped while readable signatures
and independent bodies remain available. All supported expressions record either
a type or no-normal-value completion; later IR lowering can consume these tables.
Branch-result equalities are submitted as each arm finishes, before checking the
next arm, to preserve source precedence.

```sh
cargo run -p compose-cli -- check examples/type_inference/valid/01_return_context.cmps
cargo run -p compose-cli -- infer examples/type_inference/errors/05_partial_signature.cmps
```

`check` succeeds silently or emits diagnostics and returns a failing exit status.
`infer` additionally renders partial expression types, including on erroneous
files. Runtime `file` execution remains separate from the initial static subset.

See [the integration specification](../docs/ast-typing-integration-spec.md) and
[the example guide](../examples/type_inference/README.md). `tests/ast.rs` tests
actual source through the complete pipeline; CLI integration tests exercise files,
rendered diagnostics and exit status. Typed IR construction, interfaces, numeric
families, user-defined types and general extension discovery remain deferred.
