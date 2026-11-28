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
mod highlight;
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
#[cfg(any(test, feature = "testing"))]
pub mod test_utils;
mod validate;
mod vfs;

pub use file::{FileId, FileTable, VirtualPath};
pub use fix::{
    Fix, FixBuilder, FixDisplay, FixPatchIndex, FixSnippet, Snippet, SnippetFixError,
    SnippetPlaceholder, SnippetTabStop,
};
pub use highlight::{Highlight, Tag, highlight};
pub use kind::*;
pub use lexer::Lexer;
pub use node::{
    Label, LabelType, LinkedChildren, LinkedNode, SyntaxChildIndex, SyntaxError,
    SyntaxErrorSeverity, SyntaxNode,
};
pub use parser::{parse, parse_body};
pub use patch::{Patch, PatchEngine};
pub use source::Source;
pub use span::Span;
pub use validate::{ValidationDiagnostic, validate};
pub use vfs::{EntryKind, NoFiles, Vfs};
