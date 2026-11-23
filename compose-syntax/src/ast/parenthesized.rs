//! Parenthesized-expression views.

use crate::SyntaxKind;
use crate::ast::macros::node;
use crate::ast::{Expr, between, expr_in};

node! {
    struct Parenthesized
}

impl<'a> Parenthesized<'a> {
    /// The expression between the parentheses.
    pub fn expr(self) -> Expr<'a> {
        expr_in(
            self.0,
            between(self.0, SyntaxKind::LeftParen, SyntaxKind::RightParen),
        )
    }
}
