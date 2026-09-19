# Infer bodies independently with uniform constraint precedence

Compose requires declared function parameter and return types, so a body's typing
depends on available signatures rather than on checking other function bodies.
Within a body, earlier accepted constraints have precedence and later conflicts
are diagnosed at the operation that introduces them, using preserved evidence.
Returns follow exactly this rule: `push(4)` before a return from a `Vec<Bool>`
function causes a return error, whereas an early return that first establishes
`Vec<Bool>` causes a later `push(4)` to fail. This avoids special return passes and
syntax-specific blame rules. Any scheduling optimization must preserve these
observable outcomes; checked callee bodies are not prerequisites for inference.
