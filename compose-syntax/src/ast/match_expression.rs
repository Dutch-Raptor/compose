//! Match-expression and arm views.

use crate::ast::Pattern;
use crate::ast::macros::node;
use crate::ast::{Expr, after, before, expr_in};
use crate::{SyntaxKind, SyntaxNode};

node! {
    struct MatchExpression
}

impl<'a> MatchExpression<'a> {
    /// The scrutinee before the arms.
    pub fn expr(self) -> Expr<'a> {
        expr_in(self.0, before(self.0, |kind| kind == SyntaxKind::LeftBrace))
    }

    pub fn match_arms(self) -> impl DoubleEndedIterator<Item = MatchArm<'a>> {
        self.0.cast_children()
    }
}

node! {
    struct MatchArm
}

impl<'a> MatchArm<'a> {
    pub fn patterns(self) -> impl Iterator<Item = Pattern<'a>> {
        self.0
            .children()
            .take_while(|node| !matches!(node.kind(), SyntaxKind::Arrow | SyntaxKind::IfKW))
            .filter_map(SyntaxNode::cast)
    }

    /// The guard between `if` and `=>`, present whenever the arm has an `if`.
    pub fn guard(self) -> Option<Expr<'a>> {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::IfKW)
            .then(|| {
                expr_in(
                    self.0,
                    crate::ast::between(self.0, SyntaxKind::IfKW, SyntaxKind::Arrow),
                )
            })
    }

    /// The arm's value after `=>`.
    pub fn expr(self) -> Expr<'a> {
        expr_in(self.0, after(self.0, |kind| kind == SyntaxKind::Arrow))
    }
}
