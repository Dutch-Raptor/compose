//! Inherent and interface implementation-block grammar.

use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::parser::funcs::fn_item_in_impl;
use crate::parser::ty::{parse_type, parse_type_args};

/// Parses an inherent or interface implementation and its methods.
pub fn impl_block(p: &mut Parser) {
    let implementation = p.before_doc_comments();
    p.assert(SyntaxKind::ImplKW);
    if p.at(SyntaxKind::Lt) {
        parse_type_args(p);
    }
    parse_type(p);
    if p.eat_if(SyntaxKind::ForKW) {
        parse_type(p);
    }
    crate::parser::ty::where_bounds(p);
    let body = p.marker();
    if !p.expect(SyntaxKind::LeftBrace) {
        p.wrap(implementation, SyntaxKind::ImplBlock);
        return;
    }
    while !p.current().is_terminator() {
        if p.at(SyntaxKind::FnKW) || p.at(SyntaxKind::PubKW) || p.at(SyntaxKind::ConcreteKW) {
            fn_item_in_impl(p);
        } else {
            p.unexpected("expected a function in an impl block", None);
        }
    }
    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
    p.wrap(implementation, SyntaxKind::ImplBlock);
}
