//! Structured diagnostics and terminal rendering for source-oriented tools.
//!
//! Build a [`diagnostic::Diagnostic`] with labelled file ranges, provide source
//! text through the [`files::Files`] trait, and pass both to [`term::emit`]. The
//! [`files::SimpleFile`] and [`files::SimpleFiles`] implementations cover common
//! in-memory use cases.

#![forbid(unsafe_code)]

pub mod diagnostic;
pub mod files;
pub mod term;
