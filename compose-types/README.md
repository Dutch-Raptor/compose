# Compose static typing

`compose-types` exposes both an AST-independent body solver and a source-file
checking pipeline. `check_file(&dyn World)` collects declarations, checks bodies
independently, and returns partial type tables plus structured errors. It performs
no terminal output or execution. The inference API remains independent of AST
lowering.
The [static typing specification](../docs/static-typing-spec.md) defines the
language behavior and acceptance cases.

Type structure and function signatures live in `compose-typeinfo`.
`Ty`, completed `Type`, and portable `DeclaredType` are phase-specific aliases of
`TypeExpr<V, E>`: completed and declared types use an uninhabited variable type.
Nominal applications use `App(declaration_identity, arguments)`; names alone never
establish equality. The solver carries inference and diagnostic state separately.

Resolved symbol lookup returns a view specific to the ID: `FunctionSymbol`,
`FieldSymbol`, or `TypeParameterSymbol`. A checked report joins declaration data
through `function(FunctionId) -> Option<FunctionInfo>` and
`field(FieldId) -> Option<FieldInfo>`. These views borrow the resolver metadata
and the declared signature or field type; missing data in a partial report yields
`None`. Callable aliases resolve to their canonical declaration.

```rust
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::{FileId, Span};
use compose_typeinfo::{FunctionId, TypeParameterId};
use compose_types::{Origin, OriginKind, Signature, Ty, Type, TypeResolver};

let file = FileId::fake("example.cmps");
let source = |id, range, kind| Origin::new(ExprId::new(id), Span::fake(file, range), kind);
let new_function = FunctionId::from_symbol(SymbolId::new(1).expect("nonzero symbol"));
let item_parameter = TypeParameterId::fresh();

// fn foo() -> Vec<Int> { Vec::new() }
fn vector_type<V, E>(element: compose_typeinfo::TypeExpr<V, E>) -> compose_typeinfo::TypeExpr<V, E> {
    compose_typeinfo::TypeExpr::app(<compose_library::foundations::types::VecValue as compose_library::foundations::types::NativeType>::identity(), vec![element])
}

let foo = Signature::new(vec![], vec![], vector_type(Ty::Int));
let mut body = TypeResolver::for_function(&foo);
body.declare(new_function, Signature::new(
    vec![item_parameter], vec![], vector_type(Ty::Param(item_parameter)),
));
let constructor = body.reference(new_function.symbol(), &source(1, 23..31, OriginKind::Definition));
let vector = body.call(&constructor, &[], &source(2, 23..33, OriginKind::Call));
body.check_return(&vector, source(3, 23..33, OriginKind::Return));

let result = body.finish();
assert!(result.is_valid());
assert_eq!(result.expression_types()[&ExprId::new(2)], vector_type(Type::Int));
```

## Producer contract

- Supply declared signatures and `compose_resolve::{SymbolId, ExprId}` identities.
  Use `compose_typeinfo::FunctionId` for callable declarations and
  `compose_typeinfo::TypeParameterId` for generic binders.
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
  Parameter `mut` is handled while binding a source function body; it does not
  constrain call arguments or participate in structural callable types.
- Check branch bodies, then supply their `Completion` to `if_expression`.
  Every available syntactic result type emits an ordinary equality constraint
  with branch provenance, including an unreachable tail. `NoNormalValue` arms
  have no result type; `UnreachableValue` retains a dead tail's type while
  recording that it cannot complete. An absent else requires `()`.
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
partial results; downstream analysis can consume either, while executable
compilation requires validity. The `compose-ir` crate constructs typed IR from a
valid checked program.

Each known type component retains its first establishment. Copying that fact or
checking a compatible requirement reuses its origin; unresolved aliases add no
establishment. Transaction rollback includes this provenance. A conflict stops at
the first incompatible component and explains the required fact's establishment,
falling back to the supplied fact when the required type was not inferred.

Diagnostics expose their primary origin, structural path, at most one
`InferenceEvidence`, and a `DiagnosticPayload` enum. A written local or parameter
type establishes its own evidence at the annotation, independently of whether an
initializer matches. That evidence travels through the same component provenance
as inferred facts, including aliases, method receiver matching, and function result
projection. Diagnostics describe it as a declared type rather than claiming that a
later use inferred a component's type. Declaration requirements and
call sites are separate structured context: return inference can point to the
return annotation, and incorrect arguments can label the function or method name.
Each payload requires exactly the data
its variant needs: compared types for mismatch/infinite-type errors, a callee
type for non-callable errors, counts for arity errors, or an unresolved-hole count.
Use `diagnostic.kind()` for classification, or match `diagnostic.payload` for its
data; there are no optional expected/actual fields to validate. Mismatch payloads
retain the full types frozen at failure, before rollback or later inference.
`Type::at_path(&diagnostic.path)` selects the conflicting component. Rendering
uses that component in the headline and shows the full expected/found types when
the conflict is nested. Structural paths remain machine-readable, not prose.
File diagnostics and CLI inference output resolve generic parameter names through
the file's symbol table. `display_with_symbols` provides the same formatting for
`Type` and `DeclaredType`; semantic equality continues to use symbol identities.
Standalone formatting without resolution information retains debug identities.
Annotation requests retain the defining expression's final type shape in the
source label. They render their own holes as `{unknown}`, preserving
known structure and keeping unrelated error holes as `Unknown`. The placeholder
is diagnostic notation: replace it with a concrete type in an annotation. `_`
is reserved for future local type-inference syntax. Hole identity and diagnostic ownership remain
structured, so future partial annotations can use the same information.
Function declarations must still fully annotate their parameters and return type;
future partial annotations are intended for local bindings, not function signatures.

Unannotated locals register their identifier and declaration spans as possible
annotation sites, without changing inference. A request suggests the first binding
whose final type includes all its missing holes. The fix inserts `: Type` after
that binding's identifier and previews the declaration using its full type, even
when the originating hole belongs to an inner constructor. No insertion is offered
for already annotated bindings, missing function signatures, or types still blocked
by another error. Bare expressions retain a general annotation hint.

`compose_syntax::Fix` carries plain patches plus an optional `FixSnippet` for one
interactive patch. `Snippet` records UTF-8 ranges and positive tab stops; repeated
occurrences of the same missing type use linked placeholders. Placeholders copy the originating generic parameter name (for example, `Item`
or `T`), falling back to `{unknown}` for unnamed holes. Inferred-type labels
still use `{unknown}`. `to_lsp_snippet()` encodes selection, escaping, and tab stops. These
fixes require user input and must not be treated as complete automatic repairs.
The LSP adapter negotiates
[`workspace.workspaceEdit.snippetEditSupport`](https://github.com/microsoft/language-server-protocol/blob/gh-pages/_specifications/lsp/3.18/types/textDocumentEdit.md)
before sending a `SnippetTextEdit`; unsupported clients can show the plain suggestion
without promising cursor selection. Interactive snippets only operate in the active
editor, as described by the [LSP snippet edit contract](https://github.com/microsoft/language-server-protocol/blob/gh-pages/_specifications/lsp/3.18/types/textEdit.md).

`Unknown::causes` contains opaque
`DiagnosticId`s. Follow local causes with `result.diagnostics[id]`, or use
`FileCheckResult::messages.errors` for file-wide lookup, including declaration errors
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
Semantic argument, parameter, type-argument, and branch positions use distinct
slot newtypes; raw offsets remain inside the modules that own their storage.

## Source checking and CLI

`FileCheckResult` groups source identity and resolution, portable declarations,
per-expression checking output, and diagnostic messages. `DeclaredType::Unknown` refers to an existing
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

The core contains Bool, Int, and String, with Unit and function types intrinsic.
Libraries supplied through `World` register nominal types and callable/member
signatures. Vec is a registered nominal generic type, not a special solver variant.
Its checked surface is `new`, `push`, `len`, and `is_empty`; temporary `[a, b]`
literals infer a shared element type. Strings support literals, annotations,
parameters/results, `len`, and `is_empty`. Vec homogeneity is enforced by checking;
unchecked execution still stores boxed values.

`while` and `for (item in vec)` return Unit, including when they run zero times or
exit with bare `break`. Body results are discarded. `continue` and function return
retain their destinations. Only a single for-binding and Vec iteration are checked;
range iteration, destructuring, public iterator APIs, indexing, optional-result
methods, and string operators remain outside the checked surface. Loop `else`,
unconditional `loop`, and valued breaks are deferred.

See [the integration specification](../docs/ast-typing-integration-spec.md) and
[the example guide](../examples/type_inference/README.md). `tests/ast.rs` tests
actual source through the complete pipeline; CLI integration tests exercise files,
rendered diagnostics and exit status. Typed IR construction, interfaces, and
user-defined types are integrated; broader numeric families and general extension
discovery remain future work.
