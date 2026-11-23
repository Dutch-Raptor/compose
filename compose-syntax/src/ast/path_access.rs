//! Namespace path-access expression views.

use crate::SyntaxKind;
use crate::ast::macros::node;
use crate::ast::{Expr, Ident, before, expr_in};

node! { struct QualifiedType }
impl<'a> QualifiedType<'a> {
    pub fn target(self) -> crate::ast::ty::Type<'a> {
        self.0.cast_first()
    }
    pub fn interface(self) -> Option<crate::ast::ty::Type<'a>> {
        self.0.children().filter_map(|node| node.cast()).nth(1)
    }
}

node! {
    struct PathAccess
}

impl<'a> PathAccess<'a> {
    /// The expression before `::`.
    pub fn target(self) -> Expr<'a> {
        expr_in(
            self.0,
            before(self.0, |kind| kind == SyntaxKind::ColonColon),
        )
    }

    pub fn member(self) -> Ident<'a> {
        self.0.cast_last()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;

    #[test]
    fn test_path_access() {
        assert_ast! {
            "foo::bar",
            path as PathAccess {
                with target: Ident = path.target() => {
                    assert_eq!(target.get(), "foo");
                }
                with member: Ident = path.member() => {
                    assert_eq!(member.get(), "bar");
                }
            }
        }
    }
}
