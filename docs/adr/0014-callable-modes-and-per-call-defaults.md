# Shared callable modes and per-call defaults

Compose represents fixed positional, variadic, and optional named parameters in one
shared callable model for native functions, source functions, closures, and function
values. Output and assertion functions exercise these general capabilities; their
names do not require special call-checker rules. Parameter modes and optional names
are semantic parts of a function type, while defaults and named declaration order
are not.

Defaults are ordinary expressions evaluated for each omitted call after explicit
arguments have been evaluated, in parameter declaration order. They are checked
and evaluated in the declaration's surrounding scope, with none of the callable's
parameters available; argument-dependent computation belongs in the body or an
explicit helper. This avoids partially initialized parameter environments and
parameter-order dependencies. It replaces closure-creation-time evaluation and avoids
requiring a restricted constant-expression language, at the cost of allowing
default expressions to have runtime effects or fail. Closure lexical captures
retain their existing immutable snapshot semantics.
