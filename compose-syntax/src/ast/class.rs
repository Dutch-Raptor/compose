//! Class declaration, field, and class-literal views.

use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeParams};
use crate::ast::{Expr, Ident};
use crate::kind::SyntaxKind;

node! {
    struct ClassDecl
}

impl<'a> ClassDecl<'a> {
    pub fn documentation(self) -> Option<ecow::EcoString> {
        crate::ast::documentation(self.0)
    }

    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }
    pub fn name(self) -> Ident<'a> {
        self.try_name().unwrap_or_default()
    }

    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn type_params(self) -> Option<TypeParams<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn fields(self) -> impl DoubleEndedIterator<Item = ClassField<'a>> {
        self.0.cast_children()
    }
}

node! {
    struct ClassField
}

impl<'a> ClassField<'a> {
    pub fn documentation(self) -> Option<ecow::EcoString> {
        crate::ast::documentation(self.0)
    }

    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// The field's name, or `None` when it is missing.
    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn ty(self) -> Type<'a> {
        self.0.cast_last()
    }

    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }
}

node! {
    struct ClassLiteral
}

impl<'a> ClassLiteral<'a> {
    /// The class named before `{`.
    pub fn target(self) -> Expr<'a> {
        crate::ast::expr_in(
            self.0,
            crate::ast::before(self.0, |kind| kind == SyntaxKind::LeftBrace),
        )
    }

    pub fn fields(self) -> impl DoubleEndedIterator<Item = ClassLiteralField<'a>> {
        self.0.cast_children()
    }
}

node! {
    struct ClassLiteralField
}

impl<'a> ClassLiteralField<'a> {
    /// The field name before `:`, or a placeholder when it is missing.
    pub fn name(self) -> Ident<'a> {
        self.try_name().unwrap_or_default()
    }

    /// The field name before `:`, or `None` when it is missing.
    pub fn try_name(self) -> Option<Ident<'a>> {
        crate::ast::before(self.0, |kind| kind == SyntaxKind::Colon)
            .iter()
            .find_map(SyntaxNode::cast)
    }

    /// The value after `:`, or the field name itself in shorthand such as `Point { x }`.
    pub fn value(self) -> Expr<'a> {
        let has_colon = self
            .0
            .children()
            .any(|node| node.kind() == SyntaxKind::Colon);
        let slot = if has_colon {
            crate::ast::after(self.0, |kind| kind == SyntaxKind::Colon)
        } else {
            self.0.children().as_slice()
        };
        crate::ast::expr_in(self.0, slot)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{AstNode, Code};

    #[test]
    fn parses_generic_field_only_class_declarations() {
        let source =
            crate::Source::from_string("class.cmps", "class Pair<T> { pub left: T, right: T }");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let class = source.module().classes().next().unwrap();
        assert_eq!(class.name().as_str(), "Pair");
        assert_eq!(class.type_params().unwrap().items().count(), 1);
        let fields: Vec<_> = class.fields().collect();
        assert_eq!(fields.len(), 2);
        assert!(fields[0].is_public());
        assert!(!fields[1].is_public());
    }

    #[test]
    fn parses_explicit_and_shorthand_class_literal_fields() {
        let source = crate::parse_body(
            "Pair { left: 1, right }",
            crate::FileId::fake("literal.cmps"),
        );
        assert!(source.errors().is_empty(), "{:#?}", source);
        let statement = source.cast::<Code>().unwrap().statements().next().unwrap();
        let crate::ast::Statement::Expr(Expr::ClassLiteral(literal)) = statement else {
            panic!("class literal")
        };
        let fields: Vec<_> = literal.fields().collect();
        assert_eq!(fields.len(), 2);
        assert_eq!(fields[0].name().as_str(), "left");
        assert_eq!(fields[1].name().as_str(), "right");
        assert_eq!(fields[1].value().to_text(), "right");
    }
}
