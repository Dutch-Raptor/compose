# Retire the syntax evaluator

The syntax-tree evaluator is removed before the typed-IR runtime is introduced.
Maintaining two execution implementations would require every language change to
preserve two semantic models and would make discrepancies appear authoritative.
The previous evaluator remains recoverable from Git history and from the branch
that preceded this decision.

During the transition, the CLI exposes formatting, resolution, type inference,
checking, and diagnostic explanation, but no file execution or REPL commands.
Execution-dependent documentation is reported as pending instead of being silently
treated as a successful static check. Parse-, resolve-, and check-stage examples
remain verified.

Execution returns only after the MIR interpreter supports the complete statically
accepted core language surface. Tests are separated into HIR emission fixtures,
monomorphisation and MIR fixtures, verifier rejection tests, and end-to-end language
execution tests. No compatibility adapter delegates unsupported IR constructs to
the retired evaluator.
