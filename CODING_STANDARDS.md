# Review standards

Apply [AGENTS.md](AGENTS.md) and the
[source-comment guide](docs/source-comments-and-workflow-terminology.md) when reviewing
changes. Automated checks cover mechanical style; this checklist covers invariant ownership.

## Invariant review

For every changed invariant-bearing type or relationship:

1. Name the invariant, its smallest cohesive owner, and the operations that enforce it.
   Grouping fields earns no encapsulation credit by itself.
2. Trace mutation paths through fields, mutable getters, returned references, constructors,
   and descendant modules. Check whether callers can bypass the enforcing operations;
   restricted visibility alone does not establish safety.
3. Check correlated indexes together. Registration, replacement, rejection, and completion
   must preserve their identity, ordering, and membership relationships.
4. Check the tests through the owner's interface. Pair compile-fail mutation examples with
   compiling examples of the same read accessors, so misspelled or missing accessors cannot
   masquerade as privacy protection. Test that rejected operations preserve earlier state.
5. Distinguish immutable checked facts from editable, unverified IR. For editable IR, identify
   the verifier that enforces each invariant and confirm verification occurs before consumption.
6. Check the abstraction's behavior as well as its fields: callers should use domain operations
   rather than coordinate backing storage themselves. Judge type and function size by cohesion,
   not an additional field-count or line-count rule.

Review is complete when each changed invariant has an identified owner, enforcement path, and
relevant test evidence, or an explicit, justified exception. Report bypasses and missing
enforcement at their code locations; a smaller struct alone is not evidence of a successful refactor.

## Compiler phase contracts

For changed semantic facts, identify the producing phase and the consuming phase. Supported
HIR source features use the [shared IR contract fixtures](compose-ir/tests/README.md), with
feature-specific assertions as well as successful emission, verification, and interchange.
Check that unsupported-feature assertions name their construct and first prove successful
checking. Report completion at the stage actually exercised; HIR coverage does not establish
MIR or execution coverage.
