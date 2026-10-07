//! Compiler and runtime crates behind the high-level `compose` API.
//!
//! Use [`syntax`] to parse and inspect source, [`library`] to define the host
//! world and native values, and [`eval`] to execute checked source. Most embedders
//! should begin with the [`crate::embedding`] guide, which connects these layers
//! into a complete host rather than calling them independently.

#[doc(inline)]
pub use compose_eval as eval;
#[doc(inline)]
pub use compose_library as library;
#[doc(inline)]
pub use compose_syntax as syntax;
