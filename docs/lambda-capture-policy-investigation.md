# Lambda capture policy investigation

> **Decision:** [ADR 0011](adr/0011-lambdas-capture-immutable-binding-snapshots.md)
> adopts implicit immutable binding snapshots and removes capture-list syntax. It also
> rejects captured-binding reassignment rather than retaining the `mut` mode considered
> in this investigation. The analysis below records the alternatives and evidence that
> informed that decision.

## Recommendation

Retire **mandatory capture enumeration**, but keep capture syntax for the cases where
the author is choosing semantics.

The recommended source contract is:

```compose
let offset = 2;
let add = { value => value + offset };          // implicit immutable owned snapshot

let count = 0;
let counter = { |mut count| => count += 1 };    // explicit mutable private snapshot

let state = box::new(0);
let read = { |ref state| => *state };            // explicit shared boxed alias
let bump = { |ref mut state| => *state += 1 };   // explicit mutable boxed alias
```

In other words, an unqualified free local or parameter is captured automatically with
the same semantics as today's plain `|x|` capture. `mut`, `ref`, and `ref mut` remain
explicit because they change rebinding or aliasing behavior. This gives the common case
the concise behavior of Swift/Kotlin/C#/Rust while preserving Compose's unusually clear
escape hatches around mutation and boxed references.

For the first type-checker milestone, support implicit immutable snapshots and explicit
`mut` snapshots. Continue to reject `ref` and `ref mut` statically until reference types
and escape/lifetime rules are designed. Do not infer reference capture merely because a
body mutates through a value: Compose has no borrow checker from which to derive a safe
mode.

An optional closed/no-capture form should remain available for dependency auditing and
allocation-sensitive code. During migration, an existing capture list can be that closed
form: no list means implicit capture; a list means exactly the listed captures. If the
language later wants implicit captures plus a few mode overrides, add an explicit default
marker (for example `|.., mut count|`) rather than silently changing the meaning of old
lists.

## What Compose does today

### Syntax and resolution

- A capture list is optional syntactically, and each entry can carry `ref` and `mut`
  modifiers (`compose-syntax/src/parser/funcs.rs:104-162` and
  `compose-syntax/src/parser/funcs.rs:190-232`).
- Resolution evaluates named-parameter defaults before entering the lambda scope, then
  resolves the capture-list names in the outer scope, creates a fresh lexical scope, and
  introduces each capture as a distinct symbol before parameters
  (`compose-resolve/src/lib.rs:701-776`).
- Only locals, parameters, flow bindings, and captures can be captured; statics and
  imports are deliberately excluded (`compose-resolve/src/symbol.rs:86-110`). A capture
  symbol records both its capture declaration and source symbol
  (`compose-resolve/src/symbol.rs:86-93`).
- That extra symbol identity is observable in tooling: go-to-definition on a use inside a
  lambda currently points to the capture declaration, not directly to the outer binding
  (`compose-lsp/README.md:30-33`).

### Evaluation and storage

- Lambda construction reads every explicit capture immediately, clones its `Value`, and
  stores a new binding in the closure's captured scope. `mut` changes only that new
  binding's reassignment permission (`compose-eval/src/expression/closure.rs:30-79`). This
  agrees with the accepted rule that `mut` permits rebinding of the captured name and does
  not mutate the caller's binding (`docs/adr/0008-mut-controls-binding-reassignment.md:12-22`).
- Invocation installs those stored bindings into a fresh VM frame
  (`compose-eval/src/expression/closure.rs:181-220`). The closure traces captured values as
  GC roots, so their reachable heap data lives with the closure
  (`compose-library/src/foundations/types/func.rs:67-76`).
- `ref` is accepted only for a `box`, and `ref mut` also requires the source binding to be
  mutable (`compose-eval/src/expression/closure.rs:117-145`).
- A free-variable visitor already computes names used from an external scope while
  respecting local, parameter, flow, and pattern bindings
  (`compose-eval/src/expression/captures_visitor.rs:9-58` and
  `compose-eval/src/expression/captures_visitor.rs:274-290`). Today it is used only to
  produce E0010 for names omitted from the explicit list
  (`compose-eval/src/expression/closure.rs:81-108` and
  `compose-library/src/foundations/types/func.rs:195-239`).

There is one semantic discrepancy to resolve before making capture implicit. Documentation
says an owned capture cannot contain a box
(`compose-error-codes/src/codes/errors/E0010_uncaptured_variable.md:30-40`), but
`validate_capture` never rejects a plain boxed capture
(`compose-eval/src/expression/closure.rs:117-145`). `Value` derives Rust `Clone`, and
`Boxed` is a cloneable heap handle (`compose-library/src/foundations/value.rs:19-34` and
`compose-library/src/foundations/types/boxed.rs:9-24`), so the `value.clone()` used for a
plain capture aliases the same box. This must become either an intentional rule or a fixed
runtime error; implicit capture must not inherit an undocumented aliasing accident.

### Static checking

The checker does not handle lambda expressions yet; they fall into its generic
"unsupported expression" path (`compose-types/src/body.rs:1020-1051`). It also reports a
resolved symbol absent from the current body's bindings/signatures as an unsupported
enclosing capture (`compose-types/src/body.rs:1032-1045`). Capture policy therefore should
be settled while adding lambda frames, rather than encoding today's mandatory list and
removing it immediately afterward.

## Evidence from other language designs

These languages do not prove one correct answer, but they expose the costs attached to
each choice.

### Rust: implicit discovery and inferred mode

Rust discovers captures from use. Without `move`, it prefers shared borrowing and
escalates to mutable borrowing or moving/copying as required; `move` forces capture by
value. Closure parameters can also be inferred from context. See the official
[Rust Reference on closure expressions](https://doc.rust-lang.org/stable/reference/expressions/closure-expr.html#capture-modes).
The detailed capture model includes four modes, capture-path precision, mode precedence,
closure-call traits, and lifetime/drop effects; see the
[Rust Reference on closure types](https://doc.rust-lang.org/reference/types/closure.html#capture-modes).

The lesson for Compose is mixed. Implicit discovery is proven ergonomic, but inferred
aliasing is coupled to Rust's borrow/lifetime and trait systems. Adopting only the surface
behavior would conceal decisions Compose currently makes explicitly without gaining
Rust's static guarantees. Compose should infer *which names* are captured, not infer
`ref`/`ref mut`.

### Swift: implicit ordinary capture, explicit exceptional policy

Swift closure expressions capture constants and variables from surrounding context and
the runtime manages their storage. Swift also uses capture lists to select exceptional
ownership behavior and warns that a closure stored on an object while strongly capturing
that object creates a reference cycle. See Swift's official
[Closures chapter](https://docs.swift.org/latest/documentation/the-swift-programming-language/closures/).

This is the closest shape to the recommendation: ordinary dependencies need no list,
while syntax remains when ownership/aliasing deserves attention. Compose's `box` avoids
copying Swift's ARC model directly, but `ref` captures can still extend reachability and
form cycles through closure values, so explicitness remains valuable.

### C++: capture defaults plus overrides

C++ supports an explicit list, an implicit capture default (`=` or `&`), and per-name
exceptions. Its specification says the captured set is determined syntactically and warns
that invoking a closure after a reference-captured entity dies is likely undefined
behavior. See the current draft's
[lambda capture section](https://eel.is/c++draft/expr.prim.lambda.capture).

This shows the value of a **closed list versus a declared default**, but also the syntax
and rule complexity of mixing them. A later Compose `..` default marker would provide the
useful distinction without importing C++'s lifetime hazards or capture-path grammar.

### Kotlin and C#: implicit shared variables

Kotlin closures can access outer variables and modify them directly; see the official
[Kotlin closures documentation](https://kotlinlang.org/docs/lambdas.html#closures).
C# likewise captures the variable rather than merely its current value, extends its
lifetime to at least that of the delegate/expression tree, and notes that the captured
variable can be exposed to multiple threads; see the
[C# language specification, anonymous-function outer variables](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/expressions#12226-outer-variables).
C# provides `static` lambdas to prohibit capture and make that intent explicit; see the
official [lambda guidance](https://learn.microsoft.com/en-us/dotnet/csharp/fundamentals/types/delegates-lambdas#keep-lambda-expressions-self-contained).

Compose should not silently adopt this shared-variable model. It would conflict with the
accepted meaning of `mut`, change results after outer reassignment, require storage
hoisting, and make escaping closures observable in new ways. Immutable owned snapshots
are more compatible with the current interpreter and language model.

## Trade-off matrix

| Policy | Common-case DX | Mutation/alias clarity | Refactoring behavior | Runtime/checker work |
| --- | --- | --- | --- | --- |
| Keep exact explicit lists | No accidental captures, dependencies visible | Excellent | Adding a free use fails until list changes | Lowest increment, but duplicates body dependencies in syntax |
| Implicit shared-variable capture | Best brevity | Poor without a borrow/concurrency model | Adding a free use can extend lifetime and introduce shared mutation | Highest: hoisted cells, escape rules, cycles |
| Rust-like inferred capture mode | Excellent when backed by ownership types | Compiler-derived but sophisticated | Small body edits can change closure traits/lifetimes | Far beyond the current type model |
| **Implicit immutable snapshot + explicit modes** | **Brief common case** | **Alias/rebinding remains marked** | New free reads silently add stored values, but do not share outer rebinding | **Moderate and close to current VM** |
| No list = implicit; list = exact (migration hybrid) | Brief unless auditing/modes are needed | Excellent in exact form | Audited lambdas reject accidental dependency growth | Moderate; existing source stays meaningful |

## Detailed consequences of the recommendation

### Semantics and diagnostics

1. Capture only resolved local-like symbols: locals, parameters, flow bindings, and outer
   captures. Imports, statics, functions, and types remain ordinary resolved names and do
   not occupy closure storage.
2. Capture at lambda creation, not first invocation. This preserves today's evaluation
   timing and snapshot behavior.
3. Implicit capture is immutable and by owned snapshot. Reassigning the outer binding
   later is not visible inside the lambda. Object/class identity contained in the value
   remains whatever normal `Value::clone()` promises.
4. `mut x` is a mutable lambda-local snapshot; it does not change the outer binding.
5. `ref x`/`ref mut x` remain explicit boxed aliases. Their static design is deferred.
6. An unknown name is still an ordinary unresolved-name error. A known but illegal
   cross-boundary entity receives a capture-specific diagnostic.
7. A closed capture list should report an omitted free variable at its use and offer two
   fixes: add it to the list, or opt into the implicit/default marker when that syntax is
   introduced.
8. Warn on unused explicit entries. Implicit captures, by construction, cannot be unused.
9. Tooling should show capture mode and source binding on hover. Go-to-definition from a
   captured use should preferably reach the source declaration; the capture clause can
   remain a reference site rather than an artificial declaration.

### Refactoring hazards

Implicit capture makes adding an outer-name reference a semantic change without a header
diff: closure size grows and a value's lifetime may extend. This is the strongest argument
for retaining an opt-in closed/no-capture form. It is not a reason to require lists on all
lambdas: with owned immutable snapshots, the change does not silently introduce shared
outer-variable mutation, which is the most surprising behavior in Kotlin/C#-style models.

Shadowing remains important. Capture discovery must operate on resolved symbol identity,
not spelling. Renaming a local or adding a lambda-local binding must update whether a use
crosses the lambda boundary. The resolver is therefore the authority for static capture
classification; the type checker should consume its result instead of reimplementing
lexical analysis.

### Nested lambdas

The current runtime visitor deliberately skips nested lambda bodies and only treats their
explicit list entries as dependencies (`compose-eval/src/expression/captures_visitor.rs:108-123`).
That works only because lists are mandatory. With implicit capture, this program requires
`x` to be retained transitively by the outer closure so it is available when the inner
closure is later constructed:

```compose
let make = {
    let inner = { => x };
    inner
};
```

The analysis must therefore compute free symbols across lambda boundaries and propagate
an inner lambda's external requirements through each intervening escaping frame. Since
recursive lambdas are intentionally unsupported by the new checker, this is a lexical
fixed-point/tree problem rather than general runtime recursion. The interpreter's dynamic
visitor still needs equivalent behavior for unchecked execution.

## Implementation outline

1. **Add resolver-owned capture metadata.** While resolving a lambda body, any use that
   resolves to a local-like symbol outside the current lambda boundary records a capture
   keyed by `SymbolId`, first-use span, and mode. Create a synthetic capture symbol even
   when there is no source capture declaration; make the declaration ID optional or point
   navigation directly to the source symbol.
2. **Define list policy explicitly.** Initially: absent list means implicit immutable
   captures; present list means today's exact set and modes. Reject or diagnose a free use
   omitted from an exact list. This is backward-compatible for valid programs and turns
   previously invalid list-free closures into valid ones.
3. **Feed the checker capture bindings.** A lambda frame maps each capture symbol to the
   source binding's inference type in the shared solver. Plain and `mut` have the same
   value type; mutability affects assignment checks, not the structural `Fn(...) -> ...`
   type.
4. **Replace E0010's global rule.** E0010 remains useful only for closed lists. Remove the
   interpreter path that treats every discovered free name as an error for list-free
   lambdas.
5. **Teach evaluation to materialize implicit snapshots.** Reuse the visitor initially,
   but return capture records rather than unresolved-error names, clone the bindings into
   `Closure.captured`, and implement transitive nested-lambda discovery. Longer term, share
   a syntax-level free-variable analysis between resolution and evaluation or make checked
   execution consume resolver metadata; do not let two independent algorithms define the
   language indefinitely.
6. **Resolve boxed-value semantics first.** Either reject implicit/plain capture of `box`
   and require `ref`, matching documentation, or explicitly define plain box capture as a
   new independent box and implement that deep/shallow clone deliberately. Merely cloning
   the heap handle makes an unmarked implicit capture an alias and violates the proposed
   safety boundary.
7. **Update LSP behavior and docs.** Navigation, find-references, hover mode, E0010, the
   language guide, and formatter all currently expose explicit capture identity or syntax.

## Migration plan

1. Ship list-free implicit immutable capture while preserving every existing explicit
   list as a closed list with unchanged behavior.
2. Add warnings only for redundant plain entries if desired; do not auto-remove a whole
   list when doing so would discard its closed/audited property.
3. Provide a mechanical code action to convert an exact list to implicit form. The action
   removes only plain entries and must retain mode overrides; until an implicit-default
   marker exists, it should decline mixed lists rather than change behavior.
4. If experience shows mixed exact lists are too verbose, introduce `..` as an explicit
   capture default: `|.., mut count|`. Keep `|x, y|` closed and `||` no-capture.
5. Defer removal of plain explicit entries indefinitely unless there is a compelling
   grammar simplification. They are useful documentation and a stable migration anchor.

## Decision summary

The best balance for Compose is **implicit dependency discovery with conservative default
semantics**, not fully implicit capture semantics. Mandatory lists impose repetitive
syntax and interfere with the intended low-annotation lambda experience. Fully inferred
borrow/reference modes would require an ownership system Compose does not have. An
immutable owned snapshot default plus explicit mutation/reference modes fits the current
VM, the accepted `mut` model, and the planned monomorphic contextual type inference.

Before implementation, one semantic question must be answered conclusively: what does a
plain capture of a `box` mean? The recommendation assumes it is forbidden (therefore an
implicit use of a boxed outer value should ask for `ref`/`ref mut`) because that matches
the published documentation and keeps aliasing explicit. If instead all `Value` clones
are intentionally handle-like snapshots, the language should state that plainly and the
case for retaining explicit capture lists becomes materially stronger.
