# Snippets have explicit language context

Tests and documentation distinguish body snippets from module/program source.
Simple snippets default to a function-body context, with ordinary local-item rules;
module behavior uses explicitly supplied module source. The harness must not
automatically lift declarations into module scope, because doing so changes
visibility and what an example proves.

Diagnostics, secondary labels, and suggested edits refer to the original snippet
text and coordinates, including Unicode byte offsets. Any generated context needs
an explicit mapping, and errors originating in that context must be identifiable
as harness failures. Syntax-fragment tests parse body contents directly through
the ordinary body grammar, including recovery and complete-input checks. Tests of
later layers generate ordinary module source containing a typed wrapper function,
then use production analysis and function invocation. Source mapping also covers
expression identity and lookup. `Source` continues to represent module source;
fragment parsing does not weaken its invariant.

Body snippets follow ordinary value-discard rules: a trailing expression supplies
a value, while a trailing semicolon discards it. Historical tests that assert the
value of a semicolon-terminated statement must migrate rather than preserve that
special behavior. Body snippets default to a Unit return contract; value tests
supply an explicit Compose return type, providing the same return expectation as
an ordinary named function rather than introducing test-only return inference.

Ordinary source-based layer tests run all preceding layers and require them to
pass before testing their own layer. Fault-tolerance tests deliberately exercise
resolution and type checking despite invalid source, so earlier errors do not
prevent those tests from reaching their target layer. Ordinary tests assert that
preceding stages succeeded; recovery tests assert expected earlier diagnostics
and then inspect recovered symbols, types, or tooling results. Both use the same
production recovery capabilities and retain earlier diagnostics.
Fault-tolerant analysis is also required by the LSP and
other tooling that operates on incomplete or invalid source; it is not solely a
testing exception. Direct algorithm unit tests may construct their own inputs;
they do not need to run the source pipeline. Runnable snippets and documentation
therefore parse, resolve, and
type-check successfully before execution; expected failures belong to the layer
under test. There is no unchecked evaluator convenience route.

Snippets execute independently. Fixtures may customise library registrations and
supply module files, but separate snippets do not share runtime bindings. Retire
the append-source-and-execute-new-root-children session contract rather than define
a second execution model for tests. Documentation already uses independent fences.

Setup declarations ordinarily remain local to the snippet body. Separate module
setup is justified only by examples whose intended semantics require module scope;
local types alone do not require it. Use explicit full module/program fixtures for
these cases, including hidden scaffolding in explicitly marked module documentation
examples. A separate module-setup-plus-body convenience API is deferred until real
examples justify it. Function wrappers preserve home-module identity, but do not
make body-local declarations into module exports.

Value snippets invoke an ordinary function with their declared result type rather
than treating that function as executable `main`, whose result contract is
restricted to Unit or never.

Cross-file source tests share a fixture builder beginning with `.entrypoint(...)`
and allowing `.file(...)` additions. Only the entry file may use the body-snippet
convenience form; auxiliary files are module source as authored. The entry path is
explicit. Use a shared `TestWorld` implementation with source-store overlays and
an explicit isolated project boundary for ordinary fixtures, while retaining
filesystem-backed fixtures for project discovery and filesystem semantics. Both
use production module discovery and linking rather than manufacturing graphs.

Documentation supports explicit named-file example groups. Each group is one
independent fixture with an entry path; ordinary fences remain independent body
snippets. Rendering and generated doctests consume the same fixture definition.
Groups use explicit `example(name)` identifiers and `entrypoint(path)` / `file(path)`
fence metadata. Collect a group before evaluation, require exactly one entrypoint,
and reject duplicate file paths. Grouped output expectations identify their
example explicitly. Entry fences can be body snippets or explicitly marked module
source; auxiliary files are module source. A body containing calls to a declared
child module needs an explicit module-source entry with the `mod` declaration.

Shared `TestWorld` support lives in `compose-test-support`, depending only on
syntax, project, and library. Stage adapters remain in their owning crates;
syntax-fragment helpers remain syntax-local. Documentation can depend on support
normally. Start with the builder; macros may supplement it when repeated usage
justifies them.

Documentation targets execution by default and supports `stage(parse)`,
`stage(resolve)`, and `stage(check)` for static examples. Ordinary examples require
preceding stages to pass; explicit recovery examples declare expected earlier
diagnostics and inspect later analysis. Rendering and generated doctests use the
same stage and recovery contract.
