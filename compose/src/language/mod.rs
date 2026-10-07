//! Compose language guide and verified examples.
//!
//! Begin with [`C1_Overview`], then continue through variables, functions, and
//! patterns in the numbered chapters re-exported by this module. The
//! [`interfaces`] guide covers generic contracts and dispatch; [`Error_Codes`]
//! explains individual diagnostics with examples that run as documentation tests.
// The generated documentation module preserves the published `Error_Codes` title.
#[allow(non_snake_case)]
pub mod Error_Codes;
mod basics;
pub mod interfaces;
mod introduction;
mod patterns;

pub use basics::*;
pub use introduction::*;
pub use patterns::*;
