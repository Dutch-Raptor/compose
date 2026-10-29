# Output callables, assertions, and Never

Status: implemented and covered by checker and editor tests. The evaluator tests
that originally covered runtime behavior were retired under
[ADR 0028](adr/0028-retire-the-syntax-evaluator.md); their requirements now await
the typed-IR interpreter.
This is the milestone's design contract. The complete interface design remains
open beyond the deliberately limited interface slice below.

## Callable model

`print`, `println`, `assert`, and `panic` are ordinary, shadowable library functions.
Native and source functions share callable metadata and call checking. User-defined
functions and closures support the same parameter capabilities as native functions.

Declarations have fixed positional parameters, then at most one variadic parameter,
then optional named parameters with defaults. A variadic declaration uses
`...values: Type` and binds `Vec<Type>` inside the body. Call-site spread and required
named parameters are deferred. Named arguments follow positional arguments; unknown
and duplicate names are errors. A trailing lambda counts as positional.

Defaults are ordinary typed expressions, including calls, checked against the
parameter's declared or inferred type in the declaration's surrounding scope.
None of that callable's parameters are in scope in a default: earlier parameters,
the parameter itself, and later parameters are all unavailable. Defaults may use
surrounding constants and lexical captures under the callable's existing capture
rules. Named function items do not gain closure-like capture capabilities.

This applies to closures too. Evaluate the callee and all explicit arguments in
source order first, then evaluate omitted defaults in declaration order, once per
omitted call, using the surrounding environment rather than the call's parameter
bindings. A failure prevents remaining evaluation steps and the body from running.
Explicit
arguments use ordinary eager, left-to-right evaluation; an explicit assertion
message is evaluated even when the assertion succeeds. A future lazy message can
use a callable parameter.

Function types expose modes, as in `fn(Int, ...Display, message?: String) -> ()`.
Diagnostic-only positional labels are removed. Compatibility requires matching
fixed parameters, variadic presence and element types, and optional named parameters
by name and type. Named declaration order and defaults are not part of the type.
The result exception is that a function returning `!` satisfies a same-parameter
function type with any result. Generic references retain the existing rank-1
instantiation model; storing a generic reference produces one monomorphic value.

## Display and interfaces

`Display` has one method, `display(self) -> String`. Bare interface names in type
positions denote existential values carrying a concrete value and an implementation
witness; generic bounds such as `where T: Display` remain distinct. Output arguments are
independently packaged as Display values, allowing heterogeneous variadic calls.
`panic` has signature `fn(Display) -> !` and uses dynamic dispatch.

Expected interface types trigger existential packaging. Semantic results retain an
expression's source type, target interface, and selected implementation in a separate
coercion record. Hover shows the concrete type first and can explain the coercion.
Missing implementations are diagnosed at the expression with relevant requirement
locations; successful conversions produce no warning and internal witness IDs are
not displayed.

Initial Display implementations cover String (raw contents), Int (decimal), Bool,
Unit, Vec<T> where T: Display, and redispatch of existing Display values. Vectors
use brackets and commas and call each element's Display implementation. Classes
require explicit coherent implementations. Functions, boxes, maps, ranges,
iterators, modules, and type values are deferred.

This milestone introduces the minimum general interface machinery needed for these
contracts, following the existing coherence and witness policies. It supports
non-generic interfaces and methods, concrete implementations, and generic
implementations with bounds such as `impl<T> Display for Vec<T> where T: Display`.
Generic interfaces and generic interface methods are deferred. The interface
feature does not yet have a full design; this document does not close the remaining
interface design questions.

The initial generic bound syntax uses where clauses, for example
`fn show<T>(value: T) -> () where T: Display { ... }` and
`impl<T> Display for Vec<T> where T: Display { ... }`. Inline bounds are not part
of the initial syntax. Multiple bounds may use `+` or repeat the same type
parameter in comma-separated clauses: `where T: First + Second` and
`where T: First, T: Second` express the same cumulative requirements. Clauses for
different type parameters also use commas. Generic bodies are valid independently of callers
using their declared bounds; interface inheritance is deferred.

Receiver methods eligible for existential dispatch have a self receiver, no
method-level generics, and no Self occurrences outside the receiver. Associated
functions do not prevent existential use but are unavailable through interface
values. Automatically packaging a returned Self is feasible through a compiler-generated
dispatch wrapper but is deferred, including nested results such as Vec<Self>.

Existential coercion requires a direct coherent implementation of the expected
interface or evidence supplied by a generic bound. Existing values of the same
interface need no conversion. Conversion chains, automatic container mapping, and
cross-interface conversions are deferred. An expected Vec<Display> can guide
element-by-element packaging in an array literal, but does not convert an existing
Vec<Int> into Vec<Display>.

## Output and assertions

`print(...values: Display) -> ()` and `println(...values: Display) -> ()` accept
zero arguments, separate argument strings with one ASCII space, and differ only
in whether one newline is appended. All argument expressions are evaluated before
output begins; a panic in an argument prevents that call's output.

`assert` requires a Bool condition and accepts an optional named String message.
Its static result is always Unit, including when the condition is a constant false.
Equality helpers `assert::eq` and `assert::ne` are deferred. Runtime failure text
remains `assertion failed`, `assertion failed: details`, and `Panic: details` for
the corresponding calls. Failures retain runtime traces. Panic recovery and Result
support are future work without a settled design here.

## Never and completion

The uninhabited bottom type is spelled `!` and is allowed in ordinary type positions,
including generic arguments. Non-completing expressions satisfy expected types
without equating ! with those types. Completing branches determine a conditional's
result; two Never branches produce !. Every expression whose resolved static type
is ! is non-completing, including indirect calls.

User functions may declare ! and lambdas may infer it. A declared Never result
requires all paths to be non-completing; a wholly non-completing body can also
satisfy an ordinary declared result type. Unreachable returns are checked against
declared results, so `panic(...); return 4;` is valid in an Int-returning function.
Unreachable returns do not widen an unconstrained lambda's inferred Never result.

Unreachable code remains resolved and type-checked but does not change the enclosing
non-completing result. Emit one warning per contiguous unreachable region within a
block, beginning at its first unreachable statement. Panic currently aborts
evaluation with a traced runtime failure rather than terminating the host process.

## Relationship to earlier designs

This milestone replaces the earlier exclusion of source-level Never in
`static-typing-spec.md` and extends the fixed-positional callable model. Keep
completion tracking for control-flow and unreachable checking alongside the new
bottom type. The earlier policy that unreachable tails constrain the enclosing
result is replaced by the rules above; their independent errors still surface.
The earlier closure-creation-time evaluation of defaults is replaced by per-call
evaluation. Existing immutable capture snapshots still apply to lexical values
referenced by a closure's default expressions.

Named function items are hoisted at runtime and support recursion, variadic values,
and per-call defaults. The evaluator consumes portable coercion and interface
member-selection records from checking; inference state never enters the VM.
Runtime-only legacy programs can still execute without passing static checking.
Callable and block tails now honor explicit semicolon value discards.

## Implementation sequence

1. Add ! to source types, shared type metadata, directional compatibility,
   callable results, completion inference, and unreachable warnings.
2. Extend shared callable shapes and source declarations/types; implement call
   matching, default checking, capture/resolution behavior, and per-call defaults
   for functions and closures. Complete source function runtime binding.
3. Implement the agreed interface slice: declarations, where bounds, coherent
   implementation selection, generic-body evidence, existential values, witness
   dispatch, and recorded expected-type coercions.
4. Publish truthful native signatures and implement Display for the initial types;
   enable print, println, bare assert, and panic through ordinary call checking.
5. Verify source-to-checker-to-runtime behavior and editor diagnostics, then update
   affected examples and existing design documents to the accepted contract.

## Acceptance examples

| Scenario | Required behavior |
| --- | --- |
| `println(42, "items", true)` | Independently package each argument and print `42 items true` plus a newline. |
| `print()` / `println()` | No text / one newline respectively. |
| `assert(true, message: effect())` | Evaluate the explicit message, then return Unit. |
| `assert(false)` | Static Unit result; traced runtime assertion failure. |
| Duplicate, unknown, or misplaced named argument | Targeted call diagnostic. |
| Source function or closure with an omitted default | Evaluate the default per call after explicit arguments, without access to any callable parameter. |
| `fn f(a: Int, b: Int = a)` with no surrounding `a` | Reject the default's reference to an unavailable parameter. |
| Default using a surrounding constant or constructor call | Valid when well typed; calls run only when that argument is omitted. |
| User class without Display passed to output | Error at the argument identifying the missing implementation. |
| User class with coherent Display implementation | Invoke that implementation through the packaged witness. |
| `let d: Display = 42` | Retain concrete Int information and record the Display coercion. |
| Existing `Vec<Int>` expected as `Vec<Display>` | Reject automatic container conversion. |
| `if c { 42 } else { panic("stop") }` | Result Int; panic branch does not constrain it to !. |
| Both conditional branches call a Never-returning function | Result ! and no normal completion. |
| `fn abort() -> ! { panic("stop") }` | Valid; indirect calls through a fn() -> ! also do not complete. |
| Same-parameter function type returning ! expected as one returning Int | Directional compatibility; function types remain distinct. |
| Int-returning function with `panic(...); return 4;` | Valid with an unreachable-region warning. |
| Int-returning function with `panic(...); return false;` | Return mismatch remains an error. |
| Unconstrained lambda with panic followed by a dead return | Infer !; dead return does not widen the result. |

Deferred features include call-site spread, required named parameters, generic
interfaces and generic interface methods, interface inheritance, returned-Self
packaging, conversion chains, container mapping, cross-interface conversions,
first-class polymorphic function values, equality assertion helpers, additional
Display implementations, Result, and panic recovery. Full interface design remains
open beyond this slice.
