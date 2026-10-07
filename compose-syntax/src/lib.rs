#![allow(
    dead_code,
    reason = "the lossless syntax model retains nodes and helpers for downstream tools beyond the current parser paths"
)]
//! Lossless source representation for the Compose static-analysis pipeline.
//!
//! This crate turns UTF-8 source into a recovery-capable concrete syntax tree,
//! then exposes allocation-free typed AST views, stable file/span identities,
//! diagnostics, and source edits. Resolution and type checking consume these
//! trees but live in downstream crates; parsing never assigns semantic identity
//! or assumes that malformed source prevents later analysis.
//!
//! # Example
//!
//! ```
//! use compose_syntax::Source;
//!
//! let source = Source::from_string("hello.cmps", "fn main() {}");
//! assert!(source.root_node().errors().is_empty());
//! ```

/// Typed, read-only views over the lossless syntax tree.
pub mod ast;
mod file;
mod fix;
mod kind;
mod lexer;
mod node;
mod parser;
mod patch;
mod precedence;
mod scanner;
mod set;
mod source;
mod span;
/// Assertion and inspection helpers for syntax-focused tests.
pub mod test_utils;

pub use file::FileId;
pub use fix::{
    Fix, FixBuilder, FixDisplay, FixSnippet, Snippet, SnippetFixError, SnippetPlaceholder,
};
pub use kind::*;
pub use lexer::Lexer;
pub use node::Label;
pub use node::LabelType;
pub use node::SyntaxError;
pub use node::SyntaxErrorSeverity;
pub use node::SyntaxNode;
pub use parser::{parse, parse_body};
pub use patch::{Patch, PatchEngine};
pub use source::Source;
pub use span::Span;
