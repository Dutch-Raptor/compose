//! Class declarations, fields, and class-literal expressions.

use crate::kind::SyntaxKind;
use crate::parser::expressions::code_expression;
use crate::parser::ty::{Bounds, parse_type, parse_type_params};
use crate::parser::{Parser, Repeat, Separator};
use crate::set::syntax_set;

/// Parses a class declaration and its ordered field definitions.
pub fn class_decl(p: &mut Parser) {
    let class = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::ClassKW);
    p.expect(SyntaxKind::Ident);

    if p.at(SyntaxKind::Lt) {
        parse_type_params(p, Bounds::Optional);
    }

    let body = p.marker();
    if !p.expect(SyntaxKind::LeftBrace) {
        p.wrap(class, SyntaxKind::ClassDecl);
        return;
    }

    let mut fields = Repeat::separated(
        syntax_set!(RightBrace),
        "a class field",
        Separator::comma("expected a comma between class fields"),
    )
    .anchored(syntax_set!(PubKW));
    while let Some(p) = &mut fields.next(p) {
        class_field(p);
    }

    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
    p.wrap(class, SyntaxKind::ClassDecl);
}

/// Parses one named, typed field inside a class body.
fn class_field(p: &mut Parser) {
    let field = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.expect(SyntaxKind::Ident);
    p.expect(SyntaxKind::Colon);
    parse_type(p);
    p.wrap(field, SyntaxKind::ClassField);
}

/// Parses the field body following a class-literal type expression.
pub fn class_literal(p: &mut Parser) {
    let body = p.marker();
    p.assert(SyntaxKind::LeftBrace);

    let mut fields = Repeat::separated(
        syntax_set!(RightBrace),
        "a class literal field",
        Separator::comma("expected a comma between class literal fields"),
    );
    while let Some(p) = &mut fields.next(p) {
        let field = p.marker();
        if !p.at(SyntaxKind::Ident) {
            p.unexpected("expected a class literal field name", None);
            p.wrap(field, SyntaxKind::ClassLiteralField);
            continue;
        }
        p.assert(SyntaxKind::Ident);
        if p.eat_if(SyntaxKind::Colon) {
            code_expression(p);
        }
        p.wrap(field, SyntaxKind::ClassLiteralField);
    }

    p.expect_closing_delimiter(body, SyntaxKind::RightBrace);
}

#[cfg(test)]
mod tests {
    #[test]
    fn malformed_class_literal_field_recovers_from_keyword() {
        let source = crate::parse_body(
            "String { fn }",
            crate::FileId::fake("malformed-class-literal.cmps"),
        );

        assert_eq!(source.to_text(), "String { fn }");
        assert_eq!(source.errors().len(), 1);
    }
}
