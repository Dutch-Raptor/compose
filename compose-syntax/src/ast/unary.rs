//! Unary-expression views and operator classification.

use crate::ast::expr::Expr;
use crate::ast::macros::node;
use crate::ast::{after, expr_in};
use crate::kind::SyntaxKind;
use crate::precedence::{Precedence, PrecedenceTrait};

node! {
    struct Unary
}

impl<'a> Unary<'a> {
    pub fn op(self) -> UnOp {
        self.0
            .children()
            .find_map(|node| UnOp::from_kind(node.kind()))
            .unwrap_or(UnOp::Plus)
    }

    /// The operand after the operator.
    pub fn expr(self) -> Expr<'a> {
        expr_in(
            self.0,
            after(self.0, |kind| UnOp::from_kind(kind).is_some()),
        )
    }
}

#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub enum UnOp {
    Plus,
    Minus,
    Bang,
    Tilde,
    Star,
}

impl UnOp {
    pub fn from_kind(kind: SyntaxKind) -> Option<Self> {
        Some(match kind {
            SyntaxKind::Plus => Self::Plus,
            SyntaxKind::Minus => Self::Minus,
            SyntaxKind::Bang => Self::Bang,
            SyntaxKind::Tilde => Self::Tilde,
            SyntaxKind::Star => Self::Star,
            _ => return None,
        })
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Self::Plus => "+",
            Self::Minus => "-",
            Self::Bang => "!",
            Self::Tilde => "~",
            Self::Star => "*",
        }
    }
}

impl PrecedenceTrait for UnOp {
    fn precedence(&self) -> Precedence {
        Precedence::Prefix
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;
    use crate::ast::{BinOp, Binary, Int};

    #[test]
    fn unary_expression_binds_before_multiplication() {
        assert_ast!("-1 * 2",
            binary as Binary {
                assert_eq!(binary.op(), BinOp::Mul);
                with lhs: Unary = binary.lhs() => {
                    assert_eq!(lhs.op(), UnOp::Minus);
                    with operand: Int = lhs.expr() => {
                        assert_eq!(operand.get(), 1);
                    }
                }
                with rhs: Int = binary.rhs() => {
                    assert_eq!(rhs.get(), 2);
                }
            }
        );
    }
}
