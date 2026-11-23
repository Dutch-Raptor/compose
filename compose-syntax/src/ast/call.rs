//! Function-call views and positional/named argument access.

use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::{AstNode, Expr, Named, before, expr_in};
use crate::kind::SyntaxKind;

node! {
    struct FuncCall
}

impl<'a> FuncCall<'a> {
    /// The called expression before the arguments.
    pub fn callee(self) -> Expr<'a> {
        expr_in(self.0, before(self.0, |kind| kind == SyntaxKind::Args))
    }
    pub fn args(self) -> Args<'a> {
        self.0.cast_last()
    }
}

node! {
    struct Args
}

impl<'a> Args<'a> {
    pub fn items(self) -> impl DoubleEndedIterator<Item = Arg<'a>> {
        self.0.cast_children()
    }
}

#[derive(Debug, Clone, Copy)]
pub enum Arg<'a> {
    Pos(Expr<'a>),
    Named(Named<'a>),
}

impl<'a> AstNode<'a> for Arg<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::Named => Named::from_untyped(node).map(Arg::Named),
            _ => Expr::from_untyped(node).map(Arg::Pos),
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Arg::Pos(p) => p.to_untyped(),
            Arg::Named(n) => n.to_untyped(),
        }
    }
}
