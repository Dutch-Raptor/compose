//! Inherent and interface implementation-block grammar.

use crate::kind::SyntaxKind;
use crate::parser::funcs::{ImplementedFn, Receivers, fn_item};
use crate::parser::ty::{Bounds, parse_named_type, parse_type, parse_type_params, where_bounds};
use crate::parser::{Parser, Repeat};
use crate::set::TERMINATOR;

/// Parses the named type in an implementation header, or reports that it is missing.
fn implemented_type(p: &mut Parser) {
    if p.at(SyntaxKind::Ident) {
        parse_named_type(p);
    } else {
        p.expected("a type name");
    }
}

/// Parses an inherent or interface implementation and its methods.
pub fn impl_block(p: &mut Parser) {
    let implementation = p.before_doc_comments();
    p.assert(SyntaxKind::ImplKW);
    if p.at(SyntaxKind::Lt) {
        parse_type_params(p, Bounds::Optional);
    }
    implemented_type(p);
    let is_interface_impl = p.eat_if(SyntaxKind::ForKW);
    if is_interface_impl {
        implemented_type(p);
    }
    where_bounds(p);

    let body = p.marker();
    if !p.expect(SyntaxKind::LeftBrace) {
        return;
    }
    let expected = if is_interface_impl {
        "expected a function or associated type"
    } else {
        "expected a function"
    };
    let mut members = Repeat::new(TERMINATOR, "an implementation member");
    while let Some(p) = &mut members.next(p) {
        if p.at(SyntaxKind::FnKW) || p.at(SyntaxKind::PubKW) || p.at(SyntaxKind::ConcreteKW) {
            fn_item(p, Receivers::Allowed, ImplementedFn::Required);
            continue;
        }

        if p.at(SyntaxKind::TypeKW) {
            if !is_interface_impl {
                p.insert_error_here(
                    "associated types can only be assigned in an interface implementation",
                );
            }
            associated_type(p);
            continue;
        }

        p.unexpected(expected, None);
    }
    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);

    p.wrap(implementation, SyntaxKind::ImplBlock);
}

fn associated_type(p: &mut Parser<'_>) {
    let assoc_type_m = p.marker();
    p.expect(SyntaxKind::TypeKW);
    p.expect(SyntaxKind::Ident);
    p.expect(SyntaxKind::Eq);
    parse_type(p);
    p.expect(SyntaxKind::Semicolon);
    p.wrap(assoc_type_m, SyntaxKind::AssociatedType);
}

/// Parses a braced list of methods, reporting any other member with `expected`.
pub(super) fn method_block(p: &mut Parser, implementation: ImplementedFn, expected: &'static str) {
    let body = p.marker();
    if !p.expect(SyntaxKind::LeftBrace) {
        return;
    }
    let mut methods = Repeat::new(TERMINATOR, "a method");
    while let Some(p) = &mut methods.next(p) {
        if p.at(SyntaxKind::FnKW) || p.at(SyntaxKind::PubKW) || p.at(SyntaxKind::ConcreteKW) {
            fn_item(p, Receivers::Allowed, implementation);
            continue;
        }
        p.unexpected(expected, None);
    }
    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
}

#[cfg(test)]
mod tests {
    use crate::assert_parse_tree;

    #[test]
    fn parse_impl_with_associated_type_and_method() {
        assert_parse_tree!("impl I for Foo { type Item = Foo; fn get() {} }",
            ImplBlock [
                ImplKW
                NamedType(Ident "I")
                ForKW
                NamedType(Ident "Foo")
                LeftBrace
                AssociatedType [
                    TypeKW
                    Ident("Item")
                    Eq
                    NamedType(Ident "Foo")
                    Semicolon
                ]
                FnItem [ ... ]
                RightBrace
            ]
        )
    }

    #[test]
    fn rejects_associated_type_in_inherent_impl() {
        let syntax = crate::test_utils::test_parse("impl Foo { type Item = Foo; }");
        assert_eq!(syntax.errors().len(), 1, "{:#?}", syntax.errors());
    }

    #[test]
    fn parse_impl_with_bounds() {
        assert_parse_tree!("impl<T> Foo<T> where T: U + Bar<crate::Int> {}",
            ImplBlock [
                ImplKW
                TypeParams [ Lt TypeParam(Ident "T") Gt ]

                NamedType [
                    Ident("Foo")
                    TypeArgs [ Lt NamedType(Ident "T") Gt ]
                ]

                Bounds [
                    WhereKW
                    TypeParam [
                        Ident("T")
                        Colon
                        BoundRequirement [ NamedType(Ident "U") ]
                        Plus
                        BoundRequirement [
                            NamedType [
                                Ident("Bar")
                                TypeArgs [
                                    Lt
                                    NamedType [ Ident("crate") ColonColon Ident("Int") ]
                                    Gt
                                ]
                            ]
                        ]
                    ]
                ]
                LeftBrace
                RightBrace
            ]
        )
    }
}
