# T-0088: Each incremental registry registration re-validates the whole registry

Status: open

Severity: low. Standards: proportionality.

Every `register_*` (`compose-typeinfo/src/registry.rs:569-613`) clones the registry into a builder
and re-runs full validation, including the reserved-conflict proof search with a budget of 4096
steps per interface. The library calls it per native type or function
(`compose-library/src/lib.rs:116, 134`; `compose-library/src/interfaces.rs:455, 474`), so library
construction grows quadratically while the batching `TypeInfoBuilder` goes unused. Cost impact is
not measured.

Fix sketch: have the library collect into a builder and call `finish` once.
