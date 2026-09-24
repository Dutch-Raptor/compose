# Compose

## Language

**Language core**:
The primitives and interfaces defined by Compose itself for its language semantics.
Libraries extend the available types and implement core interfaces.

**Body inference**:
Compose's determination of types inside one function using its declared parameter
and return types and the requirements of its body; checking other function bodies
is not a prerequisite.

**Return expectation**:
The type required of a returned expression by a Compose function's declaration.
It participates at the return site, under the same precedence as other requirements.

**Constraint precedence**:
Compose's rule that an earlier accepted requirement establishes types for later
requirements; a later conflict does not revise that earlier requirement.

**Generic body validity**:
A Compose generic definition's correctness for every type argument allowed by its
declared bounds, determined independently of whether or how that definition is used.

**Unknown**:
Unavailable type information associated with an originating diagnostic. Known
surrounding structure remains useful; dependent checks carry that cause instead of
reporting the same problem again.

**Blocked requirement**:
A Compose typing requirement whose validity cannot be established because needed
type information is unavailable due to an existing error.

**Error dependency**:
An existing error that prevents a Compose typing requirement from being proved.
Its presence does not prevent independent constraints from determining a related
inference variable's type.

**Branch result**:
The value a Compose conditional branch produces when it completes normally.
A branch that returns from the enclosing function supplies no value to that
conditional's result.

**Partial signature**:
A Compose function's declared parameter and return types with invalid or missing
annotation parts left unavailable. Known parts remain usable by callers; unavailable
parts retain the declaration's originating error rather than creating use-site errors.

**Loop result**:
The value a Compose loop produces when it completes normally. `while` and `for`
produce Unit regardless of iteration count or the values produced by their bodies.
