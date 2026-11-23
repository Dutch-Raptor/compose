//! Typed, read-only views over the lossless concrete syntax tree.
//!
//! Views validate a node's syntactic kind and borrow it without lowering or
//! discarding trivia. Optional accessors represent recoverable missing syntax;
//! semantic validity remains the responsibility of downstream analysis.

mod assignment;
mod atomics;
mod binary;
mod bindings;
mod call;
mod class;
mod code;
mod control_flow;
mod documentation;
mod error;
mod expr;
mod extension;
mod field_access;
mod func;
mod implementation;
mod index_access;
mod macros;
mod match_expression;
mod module;
mod parenthesized;
mod path_access;
mod pattern;
mod range;
mod statement;
/// Typed views for type annotations and type expressions.
pub mod ty;
mod unary;

use crate::node::SyntaxNode;
use crate::span::{HasSpan, Span};
use ecow::EcoString;

pub use assignment::*;
pub use atomics::*;
pub use binary::*;
pub use bindings::*;
pub use call::*;
pub use class::*;
pub use code::*;
pub use control_flow::*;
pub use documentation::*;
pub use error::ErrorNode;
pub(crate) use error::{after, after_last, before, between, expr_in, pattern_in};
pub use expr::*;
pub use extension::*;
pub use field_access::*;
pub use func::*;
pub use implementation::*;
pub use index_access::*;
use macros::*;
pub use match_expression::*;
pub use module::*;
pub use parenthesized::*;
pub use path_access::*;
pub use pattern::*;
pub use range::*;
pub use statement::*;
pub use unary::*;

/// Lossless typed view over a [`SyntaxNode`] of one expected kind.
///
/// Implementations borrow the underlying tree; conversions never allocate or
/// discard trivia. Accessors may return placeholder nodes where parser recovery
/// intentionally preserves a typed shape.
pub trait AstNode<'a>: Sized {
    /// Casts `node` when its [`SyntaxKind`](crate::SyntaxKind) matches this view.
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self>;
    /// Returns the borrowed untyped node backing this view.
    fn to_untyped(&self) -> &'a SyntaxNode;
    /// Returns the complete source span of this typed node.
    fn span(&self) -> Span {
        self.to_untyped().span()
    }

    /// Reconstructs the node's lossless source text.
    fn to_text(&self) -> EcoString {
        self.to_untyped().to_text()
    }

    /// Recasts the same underlying node as another typed view.
    fn cast<T: AstNode<'a>>(&self) -> Option<T> {
        self.to_untyped().cast()
    }
}

impl<'a, T> HasSpan for T
where
    T: AstNode<'a>,
{
    fn span(&self) -> Span {
        AstNode::span(self)
    }
}
