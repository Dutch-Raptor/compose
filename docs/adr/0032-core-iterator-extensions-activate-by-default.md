# Core iterator extensions activate by default

Status: accepted design; implementation pending. Conflict precedence remains open.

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

ADR 0009 rejects conflicts for explicit activations. Whether default activations
follow those same rules or act as a lower-priority fallback is a separate decision:
automatically activating a blanket iterator extension can otherwise conflict with
an iterator type's inherent member or an explicitly chosen extension.
