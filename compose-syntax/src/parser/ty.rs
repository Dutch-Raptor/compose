//! Type annotations, generic arguments, and where-bound grammar.

use crate::SyntaxKind;
use crate::parser::{Parser, Repeat, Separator};
use crate::set::{STATEMENT_ANCHORS, SyntaxSet, TERMINATOR, syntax_set};
use compose_error_codes::E0009_ARGS_MISSING_COMMAS;
use compose_utils::trace_fn;

/// Tokens that end a type or follow one, such as a body's `{` or a default's `=`.
///
/// A missing type leaves them for the rule that needs them.
const TYPE_FOLLOW: SyntaxSet = TERMINATOR.union(STATEMENT_ANCHORS).union(syntax_set![
    LeftBrace, Eq, Comma, WhereKW, Arrow, ThinArrow, ForKW, Plus
]);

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
        SyntaxKind::Lt => parse_projection_type(p),
        _ => {
            p.expect(SyntaxKind::Ident);
            // A token no rule around the type can use is part of the broken type.
            if !p.at_set(TYPE_FOLLOW) && !p.at_recovery() {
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
        p.recover_until(TERMINATOR);
    }
    p.expect_closing_delimiter(m, SyntaxKind::RightParen);
    p.wrap(m, SyntaxKind::UnitType);
}

fn parse_fn_type(p: &mut Parser) {
    let m = p.marker();
    p.expect(SyntaxKind::FnKW);

    let parameters = p.marker();
    p.expect(SyntaxKind::LeftParen);
    let mut parameter_types = Repeat::separated(
        syntax_set!(RightParen),
        "a parameter type",
        Separator::comma("expected a comma between function parameter types"),
    );
    while let Some(p) = &mut parameter_types.next(p) {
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
    }
    p.expect_closing_delimiter(parameters, SyntaxKind::RightParen);
    p.wrap(parameters, SyntaxKind::FunctionTypeParameters);
    if p.expect(SyntaxKind::ThinArrow) {
        parse_type(p);
    }
    p.wrap(m, SyntaxKind::FunctionType);
}

pub fn parse_named_type(p: &mut Parser<'_>) {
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

/// Parses the `<Target as Interface>` qualifier of an expression or type path.
pub fn parse_type_qualifier(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::Lt);
    parse_type(p);
    p.expect(SyntaxKind::AsKW);
    parse_type(p);
    p.expect(SyntaxKind::Gt);
    p.wrap(m, SyntaxKind::QualifiedType);
}

/// Parses an explicitly qualified projection such as `<T as Iterator>::Item`.
fn parse_projection_type(p: &mut Parser) {
    let m = p.marker();
    parse_type_qualifier(p);
    if p.expect(SyntaxKind::ColonColon) {
        p.expect(SyntaxKind::Ident);
    }
    p.wrap(m, SyntaxKind::ProjectionType);
}

/// Parses comma-separated type arguments and associated type bindings enclosed by
/// angle brackets. Positional arguments must precede bindings.
pub fn parse_type_args(p: &mut Parser) {
    trace_fn!("parse_type_args");
    let m = p.marker();

    p.expect(SyntaxKind::Lt);

    let mut seen_binding = false;
    // No type starts with `{`, so one ends the list and is left to the body it opens.
    let mut arguments = Repeat::separated(
        syntax_set!(Gt, LeftBrace),
        "a type argument",
        Separator::comma("expected a comma between the type arguments")
            .with_code(&E0009_ARGS_MISSING_COMMAS),
    );
    while let Some(p) = &mut arguments.next(p) {
        if p.at(SyntaxKind::Ident) && p.peek_at(SyntaxKind::Eq) {
            associated_type_binding(p);
            seen_binding = true;
        } else {
            if seen_binding {
                p.insert_error_here("type arguments must precede associated type bindings");
            }
            parse_type(p);
        }
    }
    p.expect_closing_delimiter(m, SyntaxKind::Gt);

    p.wrap(m, SyntaxKind::TypeArgs);
}

/// Parses one `Member = Type` binding; the caller establishes the `Ident` `=` lookahead.
fn associated_type_binding(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::Ident);
    p.assert(SyntaxKind::Eq);
    parse_type(p);
    p.wrap(m, SyntaxKind::AssociatedTypeBinding);
}

#[derive(Debug, Copy, Clone, PartialEq)]
pub enum Bounds {
    Required,
    Optional,
}

impl Bounds {
    fn is_required(self) -> bool {
        self == Bounds::Required
    }
}

// parses `<T>`, `<T: Bound + Bound2>` into `SyntaxKind::TypeParams`
pub fn parse_type_params(p: &mut Parser, bounds: Bounds) {
    trace_fn!("parse_type_params");
    let m = p.marker();

    p.expect(SyntaxKind::Lt);

    let mut params = Repeat::separated(
        syntax_set!(Gt),
        "a type parameter",
        Separator::comma("expected a comma between the type arguments")
            .with_code(&E0009_ARGS_MISSING_COMMAS),
    );
    while let Some(p) = &mut params.next(p) {
        type_param(p, bounds);
    }
    p.expect_closing_delimiter(m, SyntaxKind::Gt);

    p.wrap(m, SyntaxKind::TypeParams);
}

fn type_param(p: &mut Parser<'_>, bounds: Bounds) {
    let m = p.marker();
    // `expect` never consumes on failure, so skip the offending token; otherwise the caller's
    // loop would see the same token forever and emit an error per iteration.
    if !p.expect(SyntaxKind::Ident) && !p.current().is_terminator() {
        p.eat();
    }

    if !p.at(SyntaxKind::Colon) && bounds.is_required() {
        p.insert_error_here("expected a type bound");
    }

    if p.at(SyntaxKind::Colon) {
        bound_requirements(p);
    }

    p.wrap(m, SyntaxKind::TypeParam);
}

/// Parses an optional `where` clause and its per-interface evidence modes.
pub fn where_bounds(p: &mut Parser) {
    if !p.at(SyntaxKind::WhereKW) {
        return;
    }
    let start = p.marker();
    p.eat();
    let mut bounds = Repeat::new(TERMINATOR.add(SyntaxKind::LeftBrace), "a where bound");
    while let Some(p) = &mut bounds.next(p) {
        type_param(p, Bounds::Required);
        if !p.eat_if(SyntaxKind::Comma) {
            break;
        }
    }
    p.wrap(start, SyntaxKind::Bounds);
}

fn bound_requirements(p: &mut Parser<'_>) {
    p.expect(SyntaxKind::Colon);
    bound_requirement(p);
    while p.eat_if(SyntaxKind::Plus) {
        bound_requirement(p);
    }
}

fn bound_requirement(p: &mut Parser) {
    let m = p.marker();
    p.eat_if(SyntaxKind::ConcreteKW);
    parse_type(p);
    p.wrap(m, SyntaxKind::BoundRequirement);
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

    #[test]
    fn a_missing_type_leaves_what_follows_it_to_the_enclosing_rule() {
        for text in [
            "extension H for { fn half(self) -> Int { 1 } }",
            "impl Shape for { fn area(self) -> Int { 1 } }",
            "fn f() -> { 1 }",
            "fn f(a: , b: Int) {}",
            "fn f(a: = 1) {}",
            "fn f<T>(a: T) where T: { }",
            "fn f() { let x: = 1; }",
            "fn f() { let g = { x: => x }; }",
            "fn f() -> Vec<Int { 1 }",
        ] {
            let root = crate::test_utils::test_parse_module(text);
            assert_eq!(root.errors().len(), 1, "{text}: {:#?}", root.errors());
        }
    }

    #[test]
    fn a_missing_type_consumes_a_token_nothing_else_can_use() {
        let root = crate::test_utils::test_parse_module("fn f() { let x: 5 = 1; }");
        assert_eq!(root.errors().len(), 1, "{:#?}", root.errors());
    }

    #[test]
    fn parses_qualified_projection() {
        crate::assert_parse_tree!("let item: <T as Iterator<U>>::Item = value",
            LetBinding [
                LetKW
                Ident("item")
                Colon
                ProjectionType [
                    QualifiedType [
                        Lt
                        NamedType(Ident "T")
                        AsKW
                        NamedType [
                            Ident("Iterator")
                            TypeArgs [ Lt NamedType(Ident "U") Gt ]
                        ]
                        Gt
                    ]
                    ColonColon
                    Ident("Item")
                ]
                Eq
                Ident("value")
            ]
        )
    }

    #[test]
    fn parses_associated_type_bindings_after_arguments() {
        let syntax = crate::test_utils::test_parse("let x: Add<Rhs, Output = Result> = value;");
        assert!(syntax.errors().is_empty(), "{:#?}", syntax.errors());

        let binding = syntax
            .children()
            .find_map(crate::SyntaxNode::cast::<crate::ast::LetBinding>)
            .expect("binding");
        let arguments = binding
            .type_annotation()
            .and_then(crate::ast::ty::Type::args)
            .expect("arguments");
        assert_eq!(arguments.items().count(), 1);
        let bindings: Vec<_> = arguments.bindings().collect();
        assert_eq!(bindings.len(), 1);
        assert_eq!(bindings[0].name().get(), "Output");
        assert_eq!(bindings[0].ty().ident().get(), "Result");
    }

    #[test]
    fn rejects_type_arguments_after_associated_type_bindings() {
        let syntax = crate::test_utils::test_parse("let x: Add<Output = Result, Rhs> = value;");
        assert!(!syntax.errors().is_empty());
    }
}
