//! Field-access expression views.

use crate::SyntaxKind;
use crate::ast::macros::node;
use crate::ast::{Expr, Ident, before, expr_in};

node! {
    struct FieldAccess
}

impl<'a> FieldAccess<'a> {
    /// The expression before `.`.
    pub fn target(self) -> Expr<'a> {
        expr_in(self.0, before(self.0, |kind| kind == SyntaxKind::Dot))
    }
    pub fn field(self) -> Ident<'a> {
        self.0.cast_last()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;

    #[test]
    fn field_access() {
        assert_ast!(
            "foo.bar",
            field_access as FieldAccess {
                with target: Ident = field_access.target() => {
                    assert_eq!(target.get(), "foo");
                }
                with field: Ident = field_access.field() => {
                    assert_eq!(field.get(), "bar");
                }
            }
        )
    }
}
