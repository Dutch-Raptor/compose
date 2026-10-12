//! Compiler crates behind the high-level `compose` API.
//!
//! Use [`syntax`] to parse and inspect source, [`project`] to discover a module tree,
//! [`resolve`] to establish declaration identity, and [`types`] to check complete
//! programs. [`library`] defines the host world and language declarations consumed
//! by those phases.

#[doc(inline)]
pub use compose_library as library;
#[doc(inline)]
pub use compose_project as project;
#[doc(inline)]
pub use compose_resolve as resolve;
#[doc(inline)]
pub use compose_syntax as syntax;
#[doc(inline)]
pub use compose_types as types;
