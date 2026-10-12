//! Type annotations, generic arguments, and where-bound grammar.

use crate::SyntaxKind;
use crate::parser::Parser;
use compose_error_codes::E0009_ARGS_MISSING_COMMAS;
use compose_utils::trace_fn;

/// Parses one type expression, including function and nominal applications.
pub fn parse_type(p: &mut Parser) {
    let m = p.marker();
    if p.eat_if(SyntaxKind::Bang) {
        p.wrap(m, SyntaxKind::Type);
        return;
    }
    if p.eat_if(SyntaxKind::Underscore) {
        p.wrap(m, SyntaxKind::Type);
        return;
    }
    if p.at(SyntaxKind::LeftParen) {
        p.eat();
        if !p.at(SyntaxKind::RightParen) {
            p.insert_error_before("only the unit type () is supported in parentheses");
            while !p.current().is_terminator() {
                p.eat();
            }
        }
        p.expect_closing_delimiter(m, SyntaxKind::RightParen);
        p.wrap(m, SyntaxKind::Type);
        return;
    }
    let function = p.current_text() == "Fn";
    if !p.expect(SyntaxKind::Ident) {
        if !p.current().is_terminator() {
            p.eat();
        }
        p.wrap(m, SyntaxKind::Type);
        return;
    }

    while p.eat_if(SyntaxKind::ColonColon) {
        if !p.expect(SyntaxKind::Ident) {
            break;
        }
    }

    if function && p.at(SyntaxKind::LeftParen) {
        let parameters = p.marker();
        p.eat();
        while !p.current().is_terminator() {
            let parameter = p.marker();
            p.eat_if(SyntaxKind::MutKW);
            p.eat_if(SyntaxKind::Ellipsis);
            if p.at(SyntaxKind::Ident) && p.peek_at(SyntaxKind::Question) {
                p.eat();
                p.eat();
                p.expect(SyntaxKind::Colon);
            } else if p.at(SyntaxKind::Ident) && p.peek_at(SyntaxKind::Colon) {
                p.eat();
                p.eat();
                p.insert_error_before("optional named function parameters use `name?: Type`; positional labels are not supported");
            }
            parse_type(p);
            p.wrap(parameter, SyntaxKind::FunctionTypeParameter);
            if !p.current().is_terminator() && !p.eat_if(SyntaxKind::Comma) {
                p.insert_error_before("expected a comma between function parameter types");
            }
        }
        p.expect_closing_delimiter(parameters, SyntaxKind::RightParen);
        p.wrap(parameters, SyntaxKind::TypeArgs);
        if p.expect(SyntaxKind::ThinArrow) {
            parse_type(p);
        }
        p.wrap(m, SyntaxKind::Type);
        return;
    }

    if p.at(SyntaxKind::Lt) {
        parse_type_args(p);
    }

    p.wrap(m, SyntaxKind::Type);
}

/// Parses comma-separated type arguments enclosed by angle brackets.
pub fn parse_type_args(p: &mut Parser) {
    trace_fn!("parse_type_args");
    let m = p.marker();

    p.expect(SyntaxKind::Lt);

    while !p.current().is_terminator() {
        parse_type(p);

        if !p.current().is_terminator() && !p.eat_if(SyntaxKind::Comma) {
            p.insert_error_before("expected a comma between the type arguments")
                .with_code(&E0009_ARGS_MISSING_COMMAS)
                .with_label_message("help: insert a comma here");
        }
    }
    p.expect_closing_delimiter(m, SyntaxKind::Gt);

    p.wrap(m, SyntaxKind::TypeArgs);
}

/// Parses an optional `where` clause and its per-interface evidence modes.
pub fn where_bounds(p: &mut Parser) {
    if !p.at(SyntaxKind::WhereKW) {
        return;
    }
    let start = p.marker();
    p.eat();
    while !p.at(SyntaxKind::LeftBrace) && !p.current().is_terminator() {
        let bound = p.marker();
        parse_type(p);
        p.expect(SyntaxKind::Colon);
        p.eat_if(SyntaxKind::ConcreteKW);
        parse_type(p);
        while p.eat_if(SyntaxKind::Plus) {
            p.eat_if(SyntaxKind::ConcreteKW);
            parse_type(p);
        }
        p.wrap(bound, SyntaxKind::Bound);
        if !p.eat_if(SyntaxKind::Comma) {
            break;
        }
    }
    p.wrap(start, SyntaxKind::Bounds);
}
