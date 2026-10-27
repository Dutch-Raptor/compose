# Core iterator extensions activate by default

Status: accepted design; implementation pending.

Compose supports default extension activations, and standard iterator adapter
extensions are available in every module without an explicit `use extension`.
This prioritizes convenient iterator composition over requiring an activation
directive for routine operations such as `map`, `step_by`, and `fuse`. Ordinary
imports retain their existing meaning; default activation is its own facility.

`Iterator`, `IntoIterator`, and their `Option` result contract have canonical
language-core identities, independent of imports and shadowing. `Option` is an
ordinary generic enum defined by the core rather than a special enum representation.
The selected library supplies collection implementations and adapters. The core's
activation facility and library-provided defaults must cooperate without hard-coding
a replaceable standard-library path into source name resolution.

Inherent members and extension members with the same name may coexist. An applicable
inherent member wins dot or target-qualified lookup; the extension remains callable
through its qualified name. Without an inherent member, distinct applicable interface
or extension providers with the same name make that lookup ambiguous and require
qualification. Default activation has the same priority as explicit activation;
import order, activation order, and argument-based overloading do not select a winner.
Repeated discovery of the same provider is not a competing provider.

This supersedes ADR 0009's activation-time rejection of member collisions, including
collisions with inherent members, interfaces, and other extensions. Valid providers
can remain active together; ambiguity is diagnosed where an unqualified lookup needs
a choice. Unknown, repeated, or inaccessible names in a selective directive still
invalidate the directive as a whole. Qualification can select an otherwise shadowed
or ambiguous provider without activation. These rules preserve the distinction
between adding lookup candidates and establishing coherent interface implementations.

Generic definitions resolve calls from their declared bounds and visible providers.
Monomorphization retains that selection; a concrete argument's unrelated inherent
method does not replace an operation already selected in the generic body. Compose
does not adopt Rust's automatic borrow/dereference receiver search.
