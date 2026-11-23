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
    /// The arguments in source order, read one slot between separators at a time.
    ///
    /// A slot that holds no argument but an error, as in `f(1, , 3)`, yields that error
    /// as an [`Expr::Error`] argument, so the call keeps the arity the author wrote. Errors
    /// next to an argument in its slot, such as a missing comma, add nothing.
    pub fn items(self) -> impl DoubleEndedIterator<Item = Arg<'a>> {
        let mut items = Vec::new();
        let mut slot = Vec::new();
        let flush = |slot: &mut Vec<&'a SyntaxNode>, items: &mut Vec<Arg<'a>>| {
            let before = items.len();
            items.extend(slot.iter().filter_map(|node| node.cast::<Arg>()));
            if items.len() == before
                && let Some(error) = slot.iter().find_map(|node| node.cast())
            {
                items.push(Arg::Pos(Expr::Error(error)));
            }
            slot.clear();
        };
        for child in self.0.children() {
            if matches!(
                child.kind(),
                SyntaxKind::LeftParen | SyntaxKind::RightParen | SyntaxKind::Comma
            ) {
                flush(&mut slot, &mut items);
            } else {
                slot.push(child);
            }
        }
        flush(&mut slot, &mut items);
        items.into_iter()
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
