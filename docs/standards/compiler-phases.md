# Compiler phase contracts

A semantic fact is produced by one compiler phase and consumed by later ones. Each fact has an
identified producing phase and consuming phase.

## Review checks

For changed semantic facts, identify the producing phase and the consuming phase. Supported
HIR source features use the [shared IR contract fixtures](../../compose-ir/tests/README.md), with
feature-specific assertions as well as successful emission, verification, and interchange.
Check that unsupported-feature assertions name their construct and first prove successful
checking. Report completion at the stage actually exercised; HIR coverage does not establish
MIR or execution coverage.
