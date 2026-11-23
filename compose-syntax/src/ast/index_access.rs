//! Indexed-access expression views.

use crate::SyntaxKind;
use crate::ast::macros::node;
use crate::ast::{Expr, before, between, expr_in};

node! {
    /// A `target[index]` index access.
    struct IndexAccess
}

impl<'a> IndexAccess<'a> {
    /// The indexed expression before `[`.
    pub fn target(self) -> Expr<'a> {
        expr_in(
            self.0,
            before(self.0, |kind| kind == SyntaxKind::LeftBracket),
        )
    }

    /// The index between the brackets.
    pub fn index(self) -> Expr<'a> {
        expr_in(
            self.0,
            between(self.0, SyntaxKind::LeftBracket, SyntaxKind::RightBracket),
        )
    }
}
