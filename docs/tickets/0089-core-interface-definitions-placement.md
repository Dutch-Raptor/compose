# T-0089: Core interface definitions are hand-built twice in the foundation layer

Status: open

Severity: low. Standards: layers and contracts (layer map: core definitions belong to
language-core); proportionality.

`display_identity`/`display_definition` and `partial_eq_identity`/`partial_eq_definition`
(`compose-typeinfo/src/semantic.rs:747-830`) are near copies, consumed only by compose-library.
The layer map puts core definitions in language-core, not foundation.

Fix sketch: keep only the identities in typeinfo; move the definitions, or one shared
interface-definition builder, to compose-library.
