# Typed IR implementation plan

This plan replaces syntax-directed evaluation with a compiler pipeline whose
persistent semantic forms can serve an interpreter, bytecode generator, or native
backend. Each milestone must compile independently and end with correctness,
documentation, and legibility passes.

## Core principles

- Static analysis owns semantic decisions. Lowering consumes normalized calls,
  class layouts, place capabilities, captures, and complete implementation-witness
  plans; it never infers them again.
- Recovery and execution are separate contracts. Partial analysis supports
  diagnostics and tooling, while only `CheckedProgram` can enter lowering.
- Source provenance and meaning are separate. Spans answer where an IR item came
  from and never identify its type, declaration, or runtime behavior.
- Value and place are distinct throughout the executable pipeline. Binding
  mutability controls rebinding; class fields are mutable through class identity.
- Generic HIR preserves reusable structure and explicit evidence. MIR is fully
  monomorphic, concrete, control-flow based, and independent of backend layout.
- Every persistent IR has a verifier and a stable human-readable printer. Invalid
  IR is rejected at the Seam where it is introduced.
- Compose owns runtime data. Host integration adapts statically declared Compose
  types and functions through checked reflection.
- Edge cases amend these principles. They must not introduce alternate semantic
  paths or syntax-evaluator fallbacks.

## Milestone 0: remove the competing runtime

Remove `compose-eval` from the workspace and delete its sources. Remove CLI file
execution and the REPL while retaining static commands. Remove evaluator re-exports
from the facade crate. Keep static documentation checks operational and mark
execution-dependent documentation as pending with an explicit error/result state.

## Milestone 1: valid checked-program input

Add a `CheckedProgram` wrapper that retains the exact module graph/source snapshot
and exposes only total semantic facts. Construction succeeds only when the complete
program report is valid. Keep recovering `FileCheckResult` available to tools.

Export the facts lowering requires:

- normalized arguments in parameter-slot order, including defaults and variadics;
- class field layout and member identities;
- binding and expression place capabilities;
- typed captures and patterns;
- complete static and dynamic implementation-witness plans;
- implementation kind and compile-root identities.

## Milestone 2: generic HIR

Create `compose-ir` with narrow modules: `hir`, `emit`, `source_map`, `verify`, and
`print`. HIR uses dense typed IDs and an interned type table. Structured regions
represent functions, defaults, closures, branches, loops, matches, and explicit
control terminators. Calls contain normalized operands and evidence arguments.

Add golden textual fixtures for representative checked programs. Verification
covers identity ranges, type consistency, region ownership, terminator placement,
place capabilities, evidence completeness, and source-map references.

## Milestone 3: monomorphic MIR

Add `monomorphise` and `mir`. An instance key contains the generic function,
concrete type arguments, and canonical evidence arguments. Reject unbounded
polymorphic recursion with a source diagnostic instead of a depth cutoff.

MIR consists of concrete semantic types, explicit allocations, places, loads,
stores, basic blocks, and terminators. Calls are direct function instances,
external instances, or interface-vtable slots. Closures are explicit function and
environment pairs. Vtables contain only the dynamic interface surface plus applied
interface identity, payload type, method references, and runtime provenance.

Classify operations as pure, allocation, read, write, external, failing, or
control. Begin with normalization only; layout remains a backend decision.

## Milestone 4: MIR interpreter

Create a separate interpreter crate. Its public Interface owns an `Execution` and
supports budgets, yielding, and suspended external calls. It exposes neither heap
objects nor frames. Runtime diagnostics use IR source provenance and structured
call traces.

The runtime embedding Interface provides checked `ValueRef`, `ValueMut`,
`ValueHandle`, and `CallContext` views. Compile-time declarations and runtime
bindings are registered separately and validated when linked. Host-selected compile
roots allow Rust to invoke concrete Compose functions.

## Milestone 5: restore execution surfaces

Restore CLI file execution and a new IR-oriented REPL only after the interpreter
implements the complete statically accepted core surface. Restore executable
documentation on the same runtime. Keep backend-independent language execution
tests alongside HIR, MIR, monomorphisation, and verifier suites.

## Later backends and library work

Lower verified MIR to bytecode or LLVM through adapters. Define `IntoIterator` and
`Iterator` contracts in the language core so `for` lowering follows the same
semantic path as explicit iteration; implement combinators in Compose's standard
library. Full monomorphisation and later inlining provide the basis for zero-cost
iterator abstractions.
