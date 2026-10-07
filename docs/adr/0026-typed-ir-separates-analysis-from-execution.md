# Typed IR separates analysis from execution

Only a valid checked program can be lowered to executable intermediate
representations. Static analysis may recover partial facts for diagnostics and
editor features, but the lowering Interface accepts a `CheckedProgram` whose
construction proves that the complete module graph passed parsing, resolution,
and type checking.

The compiler first emits structured generic HIR. HIR preserves source-level
control flow, typed patterns, captures, normalized call arguments, and explicit
implementation evidence. It does not repeat name resolution, type inference, or
implementation selection. Monomorphisation then produces MIR for concrete
function instances and canonical evidence arguments. MIR uses basic blocks,
explicit places and values, explicit terminators, and classified operations.

HIR and MIR own dense typed identities and intern semantic types in an IR-local
type table. Source spans record provenance only; they are never semantic keys.
Both forms have mandatory verifiers and stable textual printers. The serialized
Rust representation may derive Serde traits for tools and fixtures, but it has no
compatibility guarantee between compiler versions.

Backend adapters consume verified MIR. The first backend interprets MIR directly;
later bytecode and native-code backends must not require a second semantic model.
Optimisation initially normalizes MIR in place rather than exposing a public pass
manager.
