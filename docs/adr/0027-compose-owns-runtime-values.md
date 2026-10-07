# Compose owns runtime values

Every value visible to Compose is represented by a statically known Compose type
and owned by the Compose runtime. Injecting a type publishes an ordinary Compose
declaration in a specific module; it does not place an opaque Rust object in the
value model. Instances are allocated through the runtime so class layout, tracing,
and field invariants remain uniform.

Injected functions likewise have ordinary Compose signatures and participate in
normal static analysis. Their private implementation kind distinguishes Compose,
intrinsic, and injected bodies only after checking. A configured prelude may make
an injected module's declarations available without changing this rule.

Rust integration uses checked reflective handles such as immutable value views,
mutable value views, rooted owned handles, and a call context. These handles allow
hosts to inspect and update declared fields, allocate Compose values, and make
reentrant calls without exposing the heap or raw runtime values. External host
state such as I/O or database connections remains in the injected binding and is
never smuggled into a Compose value.

Manual `EncodeCompose` and `DecodeCompose` adapters may provide convenient mappings
for frequently used host types. They are opt-in adapters over the reflective
Interface, not requirements imposed on the Compose type system. Injected calls
return structured runtime failures, catch Rust panics at the adapter Seam where
possible, and have a suspension-capable result contract even when the initial
adapters complete synchronously.
