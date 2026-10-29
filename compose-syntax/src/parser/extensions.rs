//! Named extension-declaration grammar.

use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::parser::implementations::method_block;
use crate::parser::ty::{parse_type, parse_type_args, where_bounds};

/// Parses a named extension and its callable members.
pub fn extension_decl(p: &mut Parser) {
    let extension = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::ExtensionKW);
    if p.at(SyntaxKind::Lt) {
        parse_type_args(p);
    }
    p.expect(SyntaxKind::Ident);
    p.expect(SyntaxKind::ForKW);
    parse_type(p);
    where_bounds(p);
    method_block(p, "expected a function in an extension");
    p.wrap(extension, SyntaxKind::ExtensionDecl);
}
