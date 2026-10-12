# Rust implementation review

Scope: the new `compose-types` implementation, its fixtures, and the attached-span
helper. This is a maintainability and interface review, not a workspace-wide audit.

## Changes made

| Previous representation | Change | Reason |
| --- | --- | --- |
| `Variable.owner: usize`, evidence as `Vec<usize>` | Opaque `OriginId` | These are identities with semantic ordering, not arbitrary numbers. |
| `variables[id.0]` and origin vectors indexed manually | Private `IdStore<I, T>` with `Index<I>` / `IndexMut<I>` | Allocation, offset conversion, iteration with IDs, and ownership checks live together. |
| Unknown carries separate session and numeric slot | Unknown carries `TyVarId` | Reuses the variable's identity and ownership invariant. |
| Finalized Unknown map keyed by integers | `BTreeMap<TyVarId, Unknown>` | Prevents mixing variable keys with other identities. |
| `DiagnosticId` exposes an integer index | Opaque body-owned ID plus `Diagnostics` collection | `result.diagnostics[id]` follows causes directly and rejects IDs from other bodies. |
| Finalization groups are unnamed tuples | `IncompleteDefinition` with named fields | Makes annotation ownership and independent holes explicit. |
| Undocumented fields, variants, and helpers | Rustdoc on public and private model, output, and solver state | Explains meaning, ordering, ownership, and why Unknown differs from an inference variable. |
| Diagnostics fixtures calculate ranges and allocate expression IDs | Named source markers and resolver `ExprIdTable` | Source edits no longer require updating numeric offsets or IDs. |
| Unused dependencies left from the predecessor | Remove five direct dependencies | The manifest now describes what this implementation actually uses. |

`usize` remains appropriate for argument positions, branch positions, function
parameter positions, arity, and hole counts. These are documented counts or
positions, not identities. Storage offsets remain `usize` inside the private
storage module. The solver does not extract their representation.

The typed store is deliberately local. The existing `compose_utils::id::IdStore`
generates IDs but does not store values or provide typed indexing. Extract a
shared container only if another crate needs the same ownership semantics.

The diagnostic collection is an intentional interface change: use `.iter()` or
`.as_slice()` for ordered inspection and `diagnostics[id]` for identity lookup.
Cross-body diagnostics should be compared by semantic fields, not by their IDs.
The representative-independence test now makes that distinction explicitly.

## Follow-ups, in recommended order

### 1. Make diagnostic payloads valid by construction — completed

In [model.rs](../compose-types/src/model.rs), `TypeDiagnostic` now contains a
`DiagnosticPayload` enum alongside shared origin/evidence/path metadata. Mismatch
and infinite-type variants require both types; non-callable errors require the
callee type; arity errors carry their two counts; incomplete inference carries its
hole count. `kind()` derives classification from the payload, so there is no
independently stored kind that can disagree with its data.

[The renderer](../compose-types/src/diagnostics.rs) exhaustively matches payloads
and no longer uses `expect` for missing diagnostic information. A compile-fail
doctest protects the required mismatch fields. Rendered fixtures cover all five
variants, including an infinite-type snapshot retained after later inference.

### 2. Separate declared types from inference types

[Signature](../compose-types/src/model.rs) accepts `Ty`, so its fields can contain
body variables or Unknowns. Registration rejects those states at runtime. Its
validation also does not reject repeated generic binders or verify that every
`Param` belongs to the declaration's permitted parameter scope. These are producer
contract gaps, rather than demonstrated failures in the existing acceptance tests.

I would introduce a declared-type representation containing only primitives,
vectors, functions, and resolved generic parameters, then validate generic scope
once when building a declaration. Make validated signature fields private and
expose read-only accessors. When enclosing generic scopes are introduced, pass
their permitted IDs explicitly. Instantiation would convert declared types into
`Ty`; body checking would retain rigid parameters. Missing or invalid source
annotations would become structured errors at the future signature-collection seam.

### 3. Replace whole-store transaction snapshots when scale warrants it

[equal_with_evidence](../compose-types/src/solver.rs) clones every variable before
each equality, including bindings and evidence. `resolve` recursively walks
aliases; read-only traversal now borrows types, while mutation paths still clone
the resolved structures they need to retain. This is simple and correct for the initial milestone,
but cost grows with the entire body's state, not just the nodes a constraint changes.
Long alias chains also increase stack depth. No performance regression is claimed
here; this is a visible scaling risk that should be measured.

I would first benchmark long alias chains, nested types, and many small equalities.
Then introduce a transaction checkpoint with an undo log and an allocation
watermark. Rollback must restore bindings, owners, evidence, error dependencies,
and fresh nodes together. Use iterative representative traversal; any compression
must preserve provenance independently of parent edges. Keep the existing atomicity
and representative-independence tests as acceptance tests for this change.

### 4. Remove the hidden phase precondition from output conversion

[output](../compose-types/src/solver.rs) accepts an optional fallback diagnostic.
`Some` means an error snapshot may still contain unresolved variables; `None`
means finalization has already supplied every missing type. An unresolved variable
in the second mode causes an internal panic. Callers currently uphold the invariant,
but `Option<DiagnosticId>` does not explain these two operations.

I would provide separate `snapshot_for_error` and `finalized_type` entry points,
or an explicit projection-mode enum, and share their structural traversal. This
makes the phase dependency visible without changing Unknown semantics.

### 5. Narrow ownership exceptions and avoid unnecessary clones — completed

The implementation-wide `clippy::needless_pass_by_value` allowance is removed;
no replacement exceptions were needed. Public equality and return checks borrow
types. Calls borrow their callee, argument slice, and call origin; references and
conditional joins borrow their enclosing origin. Origins and values actually
stored by an operation remain owned.

Private equality helpers borrow types. Read-only representative traversal returns
references, avoiding recursive type clones during projection and occurs checks.
Generic references copy only parameter IDs before allocating fresh variables,
then borrow the registered signature for instantiation. Tests and the runnable
guide use the borrowed interface, with unnecessary call-site clones removed.
Transactional state snapshots and mutation-path copies remain; their larger
performance redesign is still the separate recommendation in issue 3.

### 6. Distinguish call arity wording from function-type arity wording

The renderer says “arguments” for every arity mismatch. Structural comparison of
two function values concerns parameter lists, whereas checking a call concerns
supplied arguments. The structured counts are correct; this is a presentation issue.

I would either use neutral “function arity” wording or render the appropriate
term using the recorded origin. Keep the same structural solver relation. Add a
rendered fixture for each context to protect the explanation without special-case
solver behavior.

## Validation

- Public behavior tests cover inference, rollback, Unknown recovery, provenance,
  and the new typed diagnostic lookup and cross-body rejection.
- A compile-fail doctest verifies that `TyVarId` cannot index `Diagnostics`.
- Diagnostic fixtures assert named primary/supporting ranges and render using the
  existing source diagnostic adapter.
- Passed `cargo test -p compose-types`: 31 integration tests and three doctests.
- Passed crate Clippy and Rustdoc with
  `-D missing_docs -D rustdoc::broken_intra_doc_links`.
- Formatting and whitespace checks pass. Only the pre-existing unused-code
  warnings in compose-resolve remain.

Issues 1 and 5 are implemented. Issues 2, 3, 4, and 6 remain recommendations.
AST/CLI integration and the pre-existing deleted solver remain outside scope.
