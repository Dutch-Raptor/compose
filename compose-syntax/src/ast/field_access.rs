//! Field-access expression views.

use crate::ast::macros::node;
use crate::ast::{Expr, Ident, after, before, expr_in};
use crate::{SyntaxKind, SyntaxNode};

node! {
    struct FieldAccess
}

impl<'a> FieldAccess<'a> {
    /// The expression before `.`.
    pub fn target(self) -> Expr<'a> {
        expr_in(self.0, before(self.0, |kind| kind == SyntaxKind::Dot))
    }

    /// The field name after `.`, or a placeholder when it is missing.
    pub fn field(self) -> Ident<'a> {
        self.try_field().unwrap_or_default()
    }

    /// The field name after `.`, or `None` when it is missing.
    pub fn try_field(self) -> Option<Ident<'a>> {
        after(self.0, |kind| kind == SyntaxKind::Dot)
            .iter()
            .find_map(SyntaxNode::cast)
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
