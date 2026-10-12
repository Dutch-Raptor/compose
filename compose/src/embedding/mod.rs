//! Embedding Compose during the typed-IR transition.
//!
//! An embedder supplies a [`World`](crate::World) whose source snapshot and
//! [`Library`](crate::library::Library) declarations are consumed by project
//! discovery, resolution, and static checking. A world may load files from disk,
//! retain editor overlays in memory, and virtualize input and output.
//!
//! Execution is intentionally unavailable while the typed-IR interpreter is
//! built. Hosts should use [`crate::types::check_file`] for one source or
//! [`crate::types::check_program`] with a [`crate::project::ModuleGraph`]. The
//! future runtime will accept only the valid checked-program form produced by
//! this pipeline; it will not evaluate syntax directly.
//!
//! Native declarations remain available through [`crate::library::Library`], but
//! runtime bindings will move to a separate reflective interface. Compose will
//! own every runtime value, and Rust adapters will access declared fields through
//! checked handles instead of exposing heap objects.
