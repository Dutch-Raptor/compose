# `mut` controls binding reassignment

Status: accepted.

Compose uses `let` and `let mut` to distinguish a fixed local binding from one that may
be reassigned. The distinction does not make values immutable and does not restrict
mutation through a class reference. A class method may modify its instance fields without
a mutable receiver, and visible fields may be assigned through either kind of binding.
Class fields are always writable by code that can see them; they have no separate `mut`
modifier.

Likewise, `mut` on a function parameter permits reassignment of that parameter's local
binding. It imposes no requirement on the caller and does not participate in function
type identity. The same applies to `mut self`. Lambda captures are the exception: capture
bindings are always immutable snapshots and cannot be rebound. A captured class identity
or box handle may still mutate its underlying object. This deliberately provides fewer
guarantees than access-qualified references, but avoids permissions that can be bypassed
or changed by ordinary aliasing, returns, and temporaries.

Reassigning a parameter never changes the caller's binding. A mutable parameter holding a
class reference may be redirected locally, but the caller retains its original reference;
returning that parameter simply returns whichever reference the local binding holds.

Future value-type structs do not inherit reference-mutation behavior from classes. If
Compose needs in-place mutation of stored structs, that will be designed with an explicit
reference system rather than encoded through class binding rules.
