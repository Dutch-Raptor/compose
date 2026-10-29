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
    let is_interface_impl = p.eat_if(SyntaxKind::ForKW);
    if is_interface_impl {
        parse_type(p);
    }
    crate::parser::ty::where_bounds(p);
    method_block(p, "expected a function in an impl block");
    p.wrap(implementation, SyntaxKind::ImplBlock);
}

/// Parses the braced callable-member list shared by implementations and extensions.
pub(super) fn method_block(p: &mut Parser, expected: &'static str) {
    let body = p.marker();
    if !p.expect(SyntaxKind::LeftBrace) {
        return;
    }
    while !p.current().is_terminator() {
        if p.at(SyntaxKind::FnKW) || p.at(SyntaxKind::PubKW) || p.at(SyntaxKind::ConcreteKW) {
            fn_item_in_impl(p);
        } else {
            p.unexpected(expected, None);
        }
    }
    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
}
