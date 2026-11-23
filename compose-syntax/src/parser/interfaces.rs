use crate::{
    SyntaxKind,
    parser::{
        Parser, Repeat,
        funcs::fn_item,
        ty::{Bounds, parse_type_params},
    },
};

use super::funcs::ImplementedFn;
use crate::set::TERMINATOR;

pub fn interface_decl(p: &mut Parser) {
    let start = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);

    p.expect(SyntaxKind::InterfaceKW);
    p.expect(SyntaxKind::Ident);

    if p.at(SyntaxKind::Lt) {
        parse_type_params(p, Bounds::Optional);
    }

    crate::parser::ty::where_bounds(p);

    let body = p.marker();
    p.expect(SyntaxKind::LeftBrace);
    let mut members = Repeat::new(TERMINATOR, "an interface member");
    while let Some(p) = &mut members.next(p) {
        if p.at(SyntaxKind::TypeKW) {
            associated_type_decl(p);
            if !p.eat_if(SyntaxKind::Semicolon) && !p.current().is_terminator() {
                p.expect(SyntaxKind::Semicolon);
            }
            continue;
        }

        if p.at(SyntaxKind::FnKW) || p.at(SyntaxKind::PubKW) || p.at(SyntaxKind::ConcreteKW) {
            fn_item(p, super::funcs::Receivers::Allowed, ImplementedFn::Optional);
            continue;
        }

        p.unexpected("expected an interface method or associated type", None);
    }
    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
    p.wrap(start, SyntaxKind::InterfaceDecl);
}

fn associated_type_decl(p: &mut Parser) {
    let m = p.before_doc_comments();

    p.assert(SyntaxKind::TypeKW);
    p.expect(SyntaxKind::Ident);
    p.wrap(m, SyntaxKind::AssociatedTypeDecl);
}
