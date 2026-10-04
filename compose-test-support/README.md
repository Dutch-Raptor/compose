# Shared source fixtures

`TestWorld` builds an isolated in-memory project using the production source store
and module graph. It has no resolver/checker/evaluator dependency; stage adapters
live in their owning crates.

```rust
use compose_test_support::{TestWorld, body, module};

let snippet = TestWorld::builder()
    .entrypoint("main.cmps", body("let answer = 42; answer").returns("Int"))
    .build().expect("fixture configuration");
let program = TestWorld::builder()
    .entrypoint("main.cmps", module("mod child; fn main() { child::run(); }"))
    .file("child.cmps", "pub fn run() {}")
    .build().expect("fixture configuration");
assert!(program.graph.diagnostics.is_empty());
```

Bodies default to a Unit result. Locally declared items stay local. Use module
source for exports, module declarations, and receiver-method contexts. Only the
entrypoint may be a body; additional files always contain authored module source.
Unreferenced files do not change the graph's analysis scope.

Configure `.library(...)`, `.input(...)`, and `.policy(...)` before building.
Every build creates a distinct project identity; cloned worlds share captured IO.
`.stdout()` reads captured output. `.edit(path, text)` preserves file identity and
rebuilds the graph from fresh source revisions. Disk/package/symlink integration
fixtures remain in the owning crates.

Opt into `.markers()` to strip `[[name:source]]` markup. `world.marker(file, name)`
returns authored byte coordinates. Pass that span through `.generated_span(...)`
before using a canonical expression-ID table or analysis report. Map diagnostics
with `.map_diagnostic(...)` and render against `.authored_world()`. Fix patches map
only when every range fits authored text; placeholder ranges remain relative to
replacement text. Generated-only context is identified in diagnostic notes.

`AnalysisContract::ordinary(Stage::Check)` requires preceding stages to pass.
`.recovering(Stage::Resolve, ["E0011"])` declares an exact upstream code multiset;
`"<uncoded>"` names diagnostics without a code. Recovery preserves earlier errors
while exposing later partial reports and can never permit execution. The adapters
return the stage reached so missing/unexpected expectations cannot look successful.

Result annotations resolve in the function declaration's scope. A type declared
inside a snippet body cannot be named by that wrapper's return annotation; use a
full module fixture when the result needs such a type. Local declarations used
only inside the body need no extra module setup.
