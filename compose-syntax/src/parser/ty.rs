//! Type annotations, generic arguments, and where-bound grammar.

use crate::SyntaxKind;
use crate::parser::Parser;
use compose_error_codes::E0009_ARGS_MISSING_COMMAS;
use compose_utils::trace_fn;

/// Parses one type expression, including function and nominal applications.
pub fn parse_type(p: &mut Parser) {
    let m = p.marker();
    match p.current() {
        SyntaxKind::Bang => {
            p.eat_and_wrap(m, SyntaxKind::NeverType);
        }
        SyntaxKind::Underscore => {
            p.eat_and_wrap(m, SyntaxKind::InferType);
        }
        SyntaxKind::LeftParen => {
            parse_type_with_parens(p);
        }
        SyntaxKind::FnKW => {
            parse_fn_type(p);
        }
        SyntaxKind::Ident => parse_named_type(p),
        _ => {
            p.expect(SyntaxKind::Ident);
            if !p.current().is_terminator() {
                p.eat();
            }
            p.wrap(m, SyntaxKind::MissingType);
        }
    }
}

fn parse_type_with_parens(p: &mut Parser<'_>) {
    let m = p.marker();
    p.assert(SyntaxKind::LeftParen);
    if !p.at(SyntaxKind::RightParen) {
        p.insert_error_before("only the unit type () is supported in parentheses");
        while !p.current().is_terminator() {
            p.eat();
        }
    }
    p.expect_closing_delimiter(m, SyntaxKind::RightParen);
    p.wrap(m, SyntaxKind::UnitType);
}

fn parse_fn_type(p: &mut Parser) {
    let m = p.marker();
    p.expect(SyntaxKind::FnKW);

    let parameters = p.marker();
    p.expect(SyntaxKind::LeftParen);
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
    p.wrap(m, SyntaxKind::FunctionType);
}

fn parse_named_type(p: &mut Parser<'_>) {
    let m = p.marker();
    p.assert(SyntaxKind::Ident);
    while p.eat_if(SyntaxKind::ColonColon) {
        if !p.expect(SyntaxKind::Ident) {
            break;
        }
    }

    if p.at(SyntaxKind::Lt) {
        parse_type_args(p);
    }

    p.wrap(m, SyntaxKind::NamedType);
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

#[cfg(test)]
mod tests {
    use super::*;

    fn collect_type_kinds(node: &crate::SyntaxNode, kinds: &mut Vec<SyntaxKind>) {
        if matches!(
            node.kind(),
            SyntaxKind::NamedType
                | SyntaxKind::UnitType
                | SyntaxKind::NeverType
                | SyntaxKind::FunctionType
                | SyntaxKind::InferType
                | SyntaxKind::MissingType
        ) {
            kinds.push(node.kind());
        }
        for child in node.children() {
            collect_type_kinds(child, kinds);
        }
    }

    #[test]
    fn parser_records_each_type_form_in_the_cst() {
        let syntax = crate::test_utils::test_parse(
            "let named: Map<Int> = value; let unit: () = value; let never: ! = value; let infer: _ = value; let function: fn(Int) -> Bool = value;",
        );
        assert!(syntax.errors().is_empty(), "{:#?}", syntax.errors());

        let mut kinds = Vec::new();
        collect_type_kinds(&syntax, &mut kinds);
        assert_eq!(
            kinds,
            [
                SyntaxKind::NamedType,
                SyntaxKind::NamedType,
                SyntaxKind::UnitType,
                SyntaxKind::NeverType,
                SyntaxKind::InferType,
                SyntaxKind::FunctionType,
                SyntaxKind::NamedType,
                SyntaxKind::NamedType,
            ]
        );

        let missing = crate::test_utils::test_parse("let missing: = value;");
        let mut kinds = Vec::new();
        collect_type_kinds(&missing, &mut kinds);
        assert_eq!(kinds, [SyntaxKind::MissingType]);
        assert!(!missing.errors().is_empty());
    }
}
