# Source snippets and shared test fixtures

Status: implemented. Shared fixtures and owning stage adapters are in use; workspace validation is recorded below.

The evaluator adapters recorded later in this document were removed under
[ADR 0028](adr/0028-retire-the-syntax-evaluator.md). Parse, resolve, check, and
pending-execution documentation fixtures remain current.

Compose module source contains static items. Convenient tests and documentation
use explicit body snippets without relaxing module parsing or creating a second
set of language semantics. [ADR 0025](adr/0025-snippets-have-explicit-language-context.md)
records the decisions; this document describes the implementation and migration.

## Fixture contract

Introduce `compose-test-support` with dependencies on `compose-syntax`,
`compose-project`, and `compose-library`. It owns a shared `TestWorld` and fixture
builder, not the resolver, checker, evaluator, or LSP APIs. Stage adapters remain
in their owning crates. Syntax-fragment helpers stay in `compose-syntax`.

The builder starts with `.entrypoint(...)` and accepts `.file(...)` additions.
Provide explicit entry paths and explicit body/module source forms; the following
illustrates the contract rather than fixing Rust type names:

```rust
TestWorld::builder()
    .entrypoint("main.cmps", body("let x = 1; x").returns("Int"))
    .build();

TestWorld::builder()
    .entrypoint("main.cmps", module("mod helpers; fn main() { helpers::run(); }"))
    .file("helpers.cmps", "pub fn run() { println(42); }")
    .build();
```

Only the entry may be a body snippet. Other files remain module source exactly as
authored. Body setup declarations stay local; no automatic declaration relocation
or import insertion occurs. Module declarations, exports, scope-sensitive paths,
and receiver-method contexts use full module source. Function wrappers preserve
home-module identity, but local items do not become module exports.

The world owns default or customised library registrations, deterministic input,
captured output, isolated project paths and boundary, source overlays, and named
markers. Reuse the same fixture model across source-based tests and documentation.
Add macros only if builder usage demonstrates useful repeated patterns.

Ordinary fixtures use `SourceStore` overlays and an explicit project boundary.
Use the production module graph builder and linker, including missing or competing
module paths. Overlays still need filesystem-anchored identity; isolate that anchor
and avoid accidental discovery of the repository's enclosing package. Filesystem
fixtures cover manifest discovery, canonicalisation, symlinks, package boundaries,
and closing overlays back to disk.

Fixture construction accepts invalid source and missing declared modules. Those
are language inputs for analysis, not builder failures. Duplicate fixture paths,
invalid fixture configuration, and ambiguous entry definitions are harness errors.

## Parsing and source provenance

Add an explicit body-fragment parsing entry that calls the same body grammar used
inside real functions. Consume the complete fragment and retain normal recovery,
comments, trivia, and value-discard markers. Module parsing remains strict;
`Source` remains a module-source representation. Fragment tests assert directly
against the body tree without a generated function in the asserted tree.

Later-stage body fixtures generate ordinary module source containing a typed,
parameterless function. Unit is the default return contract. Value assertions
provide a Compose return type, so ordinary return expectations guide checking.
Invoke that function through the normal callable path after successful static
analysis; do not give executable `main` an invalid non-Unit result type.

Keep generated source canonical within analysis. An explicit mapping translates
snippet-facing positions to and from generated coordinates. It covers file
identities, primary and secondary diagnostic spans, markers, expression lookup,
fixes and snippet placeholders, and edits. Auxiliary files retain their original
identities and coordinates. Keep provenance distinct from expression identity;
mapping must not accidentally merge separate expressions or declarations.

Handle Unicode byte offsets, zero-width spans, snippet boundaries, and diagnostics
involving both generated and authored text deliberately. Distinguish configuration
failures from legitimate snippet errors blamed at an enclosing function or EOF.
Do not silently drop diagnostics or clamp edits into unrelated user text. Verify
that malformed snippets cannot escape their wrapper or become valid because
generated closing syntax repairs them.

Retire the append-and-execute session helper. Audit `Source::append`: it currently
rebuilds a `Code` root despite module-source construction. Remove it if unused
after migration, or restore its module-source invariant for remaining callers;
do not preserve it as a snippet-session escape hatch.

## Layer and recovery contracts

All source tests run the production preceding stages. Ordinary tests assert those
stages succeeded before inspecting their target stage. Parsing includes lexical
diagnostics; resolution includes the applicable project-discovery/linking work.
Type tests then run checking; evaluation runs only after all static stages pass.

Recovery tests explicitly expect earlier diagnostics and inspect partial results
from later analysis. This uses production fault tolerance, also required by the
LSP and other tooling, rather than a test-only permissive mode. Preserve diagnostics
with stage and file provenance so an expected downstream error cannot be satisfied
by an unexpected earlier failure. Test independent symbols and types surviving,
and dependent operations retaining their originating error without cascades.

Recovery never authorises execution of statically invalid source. Direct algorithm
unit tests may continue to construct constraints or other inputs without source.
Classify legacy failures accordingly: valid target-layer tests, recovery tests,
earlier-stage rejection tests, or direct unit tests. Do not recreate historical
unchecked runtime behavior merely to retain an assertion.

LSP tests retain real module-source URIs, document versions, and workspace buffer
lifecycle. Migrate top-level executable fixtures into actual function bodies and
use markers for positions. Apply returned cross-file edits to the named documents,
then rebuild/reanalyse fresh snapshots. Keep disk/overlay lifecycle integration
tests. The editor does not acquire implicit body-snippet language semantics.

## Documentation contract

Ungrouped `compose` fences default to independent Unit-returning body snippets.
Provide an explicit module-source marker and return-type metadata for examples
that need those contexts. Hidden lines retain the fence's context.

Named-file groups use `example(name)` with one `entrypoint(path)` fence and optional
`file(path)` fences. Collect the entire group before evaluation. Auxiliary fences
are module source; the entry can explicitly be module source or a body snippet.
For example:

````markdown
```compose example(imports) entrypoint(main.cmps) module
mod helpers;
fn main() {
    assert(helpers::answer() == 42);
}
```

```compose example(imports) file(helpers.cmps)
pub fn answer() -> Int { 42 }
```
````

Each named group is independent. Require exactly one entry and reject duplicate
paths; grouped output expectations name the example explicitly. Ordinary output
fences retain their association with the preceding independent example.

Execution is the default target. `stage(parse)`, `stage(resolve)`, and `stage(check)`
support static examples. Explicit recovery expectations allow earlier diagnostics
while inspecting later analysis. Keep the authored source and displayed source
relationship explicit when hidden setup is present; wrapper source is never shown
as if the user authored it.

Markdown rendering and generated Rust doctests consume one parsed fixture and
expectation definition. Replace their currently separate evaluation routes with
adapters using that contract, including error-code documentation and output blocks.
Use `returns(Type)`, `module`, `stage(parse|resolve|check)`, and
`recovery upstream(stage,codes...)`. Recovery expects an exact diagnostic-code
multiset; `<uncoded>` represents a diagnostic without a registered code.

## Implementation order

1. Add shared fixture support and explicit source contexts. Establish overlay and
   filesystem backends, library/IO configuration, and named markers. Migrate one
   existing multi-file fixture to prove ordinary graph construction and identities.
2. Add body-fragment parsing and migrate syntax helpers/callers to explicit body
   or module contexts. Preserve module `Source` invariants and audit append callers.
3. Add generated function fixtures and source mappings. Establish ordinary and
   recovery adapters for resolution/checking, plus a checked function invocation
   adapter for evaluation. Verify representative value, diagnostic, and multi-file
   tests before bulk migration.
4. Migrate source-based resolution, typing, and evaluation tests. Replace the
   duplicated project worlds and retire session helpers. Update semicolon-based
   value assertions and move unreachable downstream expectations to the right
   stage or recovery contract.
5. Migrate LSP fixtures and retain workspace lifecycle coverage. Verify cross-file
   diagnostics, completion/navigation, rename/fix edits, and reanalysis after edits.
6. Implement documentation contexts, stages, recovery expectations, and named-file
   groups through shared fixtures. Migrate ordinary docs, error-code docs, generated
   doctests, and output snapshots together.
7. Audit remaining root-statement assumptions and duplicated worlds. Run affected
   crate tests and doctests, then the repository's applicable workspace checks.

## Acceptance checks

- Module source rejects executable top-level statements; a body fragment accepts
  the same statements using ordinary body grammar and complete-input recovery.
- A body tail returns its value under an explicit return type; a semicolon discards
  it. Default Unit bodies and early returns obey ordinary function rules.
- Local declarations stay local. Export/module-path examples use real module
  fixtures; wrappers do not change home-module identity.
- Ordinary layer tests fail on unexpected upstream diagnostics. Recovery tests
  retain expected earlier diagnostics and useful independent later results.
- No invalid static program reaches evaluation. Each run has independent bindings,
  deterministic input, and correctly captured output.
- Unicode spans, zero-width EOF errors, labels across files, marker expression
  lookup, fixes, and snippet placeholders refer to the right authored source.
  Malformed delimiters cannot escape or be repaired invisibly by a wrapper.
- Explicit entry paths, sibling/nested modules, missing and competing module files,
  visibility, aliases, and `root`/`self`/`super` use production project rules.
- Overlay edits invalidate dependent analysis, including newly appearing missing
  modules. LSP multi-file edits target the correct URI/version and remain valid
  after application and reanalysis.
- Documentation rendering and generated doctests agree on contexts, stages,
  diagnostics, output, and named-file groups. Hidden setup and generated wrappers
  do not corrupt authored-source coordinates.

## Implemented interfaces

- `compose-test-support::{TestWorld, body, module, AnalysisContract, Stage}` owns
  isolated overlays, production graphs, library/IO configuration, markers, and
  authored/generated source maps. `.markers()` opts into `[[name:source]]` syntax.
  `.edit(path, text)` rebuilds snapshots, including newly appearing missing modules.
- `compose-syntax::parse_body` supplies the production body grammar directly.
  `Source::append` reparses module source and cannot create a body-root source.
- `compose-resolve::fixture::resolve_fixture` and
  `compose-types::fixture::check_fixture` retain canonical reports and preceding
  diagnostics. Unexpected upstream errors stop ordinary tests. Recovery contracts
  expose partial symbols, expression IDs, and types for later-stage assertions.
- `compose-eval::test::{eval_code, eval_value, analyse_code, analyse_fixture}` uses
  those adapters. `eval_value(code, "Int")` declares a normal result contract.
  `eval_function` checks/links the program and invokes the selected ordinary function.
- Documentation uses the same definition for rendering and Rust doctests, including
  named auxiliary files, hidden setup, static stages, recovery, and stdout assertions.
  LSP fixtures remain actual function-containing documents with real URI/version
  and workspace lifecycle coverage. Filesystem-specific fixtures remain in their
  owning project/CLI/LSP integration tests.

Legacy documentation for unsupported runtime destructuring, map literals,
iterator predicates, and uninitialized-variable warnings is explicitly illustrative.
Grammar-only pattern examples use `stage(parse)`. These examples do not claim that
statically rejected programs execute. Supported examples continue to be executable.

Regression coverage includes strict modules versus body fragments, return/discard
rules, malformed wrapper boundaries, Unicode/EOF positions, fix placeholders,
missing files and overlay edits, static rejection before effects, recovered symbols
and types, independent worlds, and agreement of rendered/generated documentation.

Result annotations resolve in the function declaration's scope. A type declared
inside a snippet body cannot be named by that wrapper's return annotation; use a
full module fixture when the result needs such a type. Local declarations used
only inside the body need no extra module setup.

## Validation

- `cargo test --workspace --offline --no-fail-fast`: passed, 714 tests and doctests;
  13 existing ignored tests.
- `cargo check --workspace --offline`: passed.
- `cargo clippy -p compose-test-support --lib --offline --no-deps`: passed with
  advisory documentation/style warnings.
- Touched Rust files formatted; `git diff --check` passed.
