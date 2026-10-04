#![allow(dead_code)]
//! Lossless lexer, parser, syntax tree, typed AST views, spans, and source edits.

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
