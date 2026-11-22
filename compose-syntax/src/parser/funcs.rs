//! Function, interface-method, parameter, and closure grammar.

use crate::kind::SyntaxKind;
use crate::parser::expressions::block;
use crate::parser::statements::code;
use crate::parser::ty::{Bounds, parse_type, parse_type_params};
use crate::parser::{Parsed, Parser, Repeat};
use crate::parser::{expressions, pattern};
use crate::scanner::Delimiter;
use crate::set;
use crate::set::syntax_set;
use compose_error_codes::E0009_ARGS_MISSING_COMMAS;
use compose_utils::trace_fn;
use std::collections::HashSet;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Receivers {
    Allowed,
    Disallowed,
}

impl Receivers {
    pub fn allows_receiver(self) -> bool {
        self == Receivers::Allowed
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum TypeAnnotations {
    Required,
    Optional,
}

impl TypeAnnotations {
    fn require_type_annotations(self) -> bool {
        self == TypeAnnotations::Required
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ImplementedFn {
    Required,
    Optional,
}

impl ImplementedFn {
    fn implementation_required(self) -> bool {
        self == ImplementedFn::Required
    }

    pub fn from_is_interface(is_interface: bool) -> Self {
        if is_interface {
            ImplementedFn::Optional
        } else {
            ImplementedFn::Required
        }
    }
}

pub fn fn_item(p: &mut Parser, receivers: Receivers, implementation: ImplementedFn) {
    trace_fn!("fn_item");
    let m = p.before_doc_comments();

    p.eat_if(SyntaxKind::PubKW);
    p.eat_if(SyntaxKind::ConcreteKW);
    p.assert(SyntaxKind::FnKW);

    p.expect(SyntaxKind::Ident);

    if p.at(SyntaxKind::Lt) {
        parse_type_params(p, Bounds::Optional);
    }

    let params_start_m = p.marker();
    if !p.expect(SyntaxKind::LeftParen) {
        p.wrap(m, SyntaxKind::FnItem);
        return;
    }

    let mut seen = HashSet::new();

    if receivers.allows_receiver() && p.current_ident() == Some("self") {
        let self_m = p.marker();
        p.expect(SyntaxKind::Ident);
        p.wrap(self_m, SyntaxKind::Param);
        if !p.current().is_terminator() && !p.eat_if(SyntaxKind::Comma) {
            p.insert_error_before("expected a comma between the function arguments")
                .with_code(&E0009_ARGS_MISSING_COMMAS)
                .with_label_message("help: insert a comma here");
        }
    }

    while !p.current().is_terminator() {
        let before = p.current_end();
        let _ = param(p, &mut seen, TypeAnnotations::Required);
        // `param` leaves a token that cannot start a pattern, such as `?`, in place.
        // Consuming it as an error guarantees that each iteration advances.
        if p.current_end() == before {
            p.unexpected("expected a function parameter", None);
            continue;
        }

        if !p.current().is_terminator() && !p.eat_if(SyntaxKind::Comma) {
            p.insert_error_before("expected a comma between the function arguments")
                .with_code(&E0009_ARGS_MISSING_COMMAS)
                .with_label_message("help: insert a comma here");
        }
    }

    p.expect_closing_delimiter(params_start_m, SyntaxKind::RightParen);

    p.wrap(params_start_m, SyntaxKind::Params);

    if p.eat_if(SyntaxKind::ThinArrow) {
        parse_type(p);
    }

    crate::parser::ty::where_bounds(p);

    if implementation.implementation_required() && !p.at(SyntaxKind::LeftBrace) {
        p.insert_error_here("expected a fn implementation block");
    }

    if !implementation.implementation_required() && !p.at_set(syntax_set!(LeftBrace, Semicolon)) {
        p.insert_error_here("expected a `;` or an implementation block");
    }

    if !p.eat_if(SyntaxKind::Semicolon) {
        block(p);
    }

    p.wrap(m, SyntaxKind::FnItem);
}

pub fn args(p: &mut Parser) {
    trace_fn!("parse_args");

    debug_assert!(
        p.at_set(syntax_set!(LeftParen, LeftBrace)),
        "Expected `(` or `{{` for args, got {:?}",
        p.current()
    );
    let m = p.marker();

    if p.eat_if(SyntaxKind::LeftParen) {
        while !p.current().is_terminator() {
            arg(p);

            if !p.current().is_terminator() && !p.eat_if(SyntaxKind::Comma) {
                p.insert_error_before("expected a comma between the function arguments")
                    .with_code(&E0009_ARGS_MISSING_COMMAS)
                    .with_label_message("help: insert a comma here");
            }
        }

        p.expect_closing_delimiter(m, SyntaxKind::RightParen);
    }

    if p.at(SyntaxKind::LeftBrace) {
        // trailing lambda
        let mut scanner = p.scanner();
        scanner.next().expect("we know there is an opening `{`");
        if scanner
            .level_contains_kind(SyntaxKind::Arrow)
            .unwrap_or(false)
        {
            lambda(p);
        }
    }

    p.wrap(m, SyntaxKind::Args);
}

pub(crate) fn lambda(p: &mut Parser) {
    trace_fn!("parse_lambda");
    let m = p.marker();

    p.assert(SyntaxKind::LeftBrace);

    if p.at(SyntaxKind::Pipe) {
        p.insert_error_here(
            "explicit lambda capture lists are no longer supported; captures are implicit",
        );
        p.assert(SyntaxKind::Pipe);
        while !p.at_set(syntax_set!(Pipe, End)) {
            p.eat();
        }
        p.expect(SyntaxKind::Pipe);
    }

    let mut seen = HashSet::new();

    let param_marker = p.marker();
    let mut params = Repeat::new(syntax_set!(Arrow), "a lambda parameter");
    while params.next(p) {
        if !param(p, &mut seen, TypeAnnotations::Optional).progressed() {
            continue;
        }

        if !p.at(SyntaxKind::Arrow) && !p.eat_if(SyntaxKind::Comma) {
            p.insert_error_before("expected a comma between the function parameters")
                .with_label_message("help: insert a comma here");

            if p.at_set(set::PARAM) {
                // assume missing comma, continue
                continue;
            }

            // Skip over broken params and recover to the `=>` arrow or closing brace
            if let Ok(Some(arrow)) = p.scanner().find_in_matching_delims(SyntaxKind::Arrow) {
                // Fast path: skip directly to the arrow
                p.recover_until_node(&arrow);
            } else if let Ok(Some(closing)) = p
                .scanner()
                .with_entered_delim(Delimiter::LeftBrace)
                .matching_closing_delim()
            {
                // Fallback: skip to the end of the lambda block
                p.recover_until_node(&closing);
                p.wrap(param_marker, SyntaxKind::Params);
                p.wrap(m, SyntaxKind::Lambda);
                return;
            } else {
                // Give up: consume one token to make progress and accept lower quality diagnostics
                p.eat();
            }
        }
    }

    p.wrap(param_marker, SyntaxKind::Params);

    p.expect(SyntaxKind::Arrow);

    if p.at(SyntaxKind::RightBrace) {
        p.insert_error_here("lambda body cannot be empty");
    }

    code(p, syntax_set!(RightBrace));

    p.expect_closing_delimiter(m, SyntaxKind::RightBrace);

    p.wrap(m, SyntaxKind::Lambda)
}

fn arg(p: &mut Parser) {
    let m_mods = p.marker();

    let mut had_modifiers = false;
    had_modifiers |= p.eat_if(SyntaxKind::RefKW);
    had_modifiers |= p.eat_if(SyntaxKind::MutKW);

    let m = p.marker();
    expressions::code_expression(p);

    if p.eat_if(SyntaxKind::Colon) {
        if p[m].kind() != SyntaxKind::Ident {
            p.expected_at(m, "identifier");
        }

        if had_modifiers {
            p.convert_to_error(m_mods, "argument modifiers like `ref` and `mut` go before the expression in named arguments")
                    .with_label_message("help: move the modifiers to the right of the `=`");
        }

        expressions::code_expression(p);
        p.wrap(m, SyntaxKind::Named)
    }
}

fn param<'s>(
    p: &mut Parser<'s>,
    seen: &mut HashSet<&'s str>,
    type_annotation_ctx: TypeAnnotations,
) -> Parsed {
    trace_fn!("parse_param");
    let start = p.start();

    p.eat_if(SyntaxKind::MutKW);

    // Keep the ellipsis outside the pattern/default wrapper.
    let variadic = p.eat_if(SyntaxKind::Ellipsis);
    let pat_m = p.marker();

    let _ = pattern::pattern(p, false, false, seen);

    if type_annotation_ctx.require_type_annotations() && !p.at(SyntaxKind::Colon) {
        p.insert_error_here("type annotations are required here")
            .with_hint("insert one by adding `: <Ty>`");
    }

    if p.eat_if(SyntaxKind::Colon) {
        parse_type(p);
    }

    // Parse default parameters `a: int = 4`
    if p.eat_if(SyntaxKind::Eq) {
        if variadic {
            p.insert_error_before("variadic parameters cannot have defaults");
        }
        expressions::code_expression(p);
        p.wrap(pat_m, SyntaxKind::Named)
    }

    p.wrap(&start, SyntaxKind::Param);
    p.finish(start)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_parse_tree;
    use crate::test_utils::test_parse;
    use compose_error_codes::E0001_UNCLOSED_DELIMITER;

    #[test]
    fn lambda_with_a_parenthesized_parameter_terminates() {
        let errors = crate::test_utils::assert_recovers("{ (a) => a }");
        assert_eq!(errors[0].message, "expected a pattern");
    }

    #[test]
    fn test_parse_lambda_multiple_params() {
        assert_parse_tree!(
            "{ a, b, c => a + b + c }",
            Lambda [
                LeftBrace
                Params [
                    Param(Ident "a")
                    Comma
                    Param(Ident "b")
                    Comma
                    Param(Ident "c")
                ]
                Arrow
                Binary [
                    Ident("a")
                    Plus
                    Binary [ Ident("b") Plus Ident("c") ]
                ]
                RightBrace
            ]
        );
    }

    #[test]
    fn test_parse_closure_single_param_parens() {
        assert_parse_tree!(
            "{ a => a }",
            Lambda [
                LeftBrace
                Params [ Param(Ident "a") ]
                Arrow
                Ident("a")
                RightBrace
            ]
        );
    }

    #[test]
    fn test_parse_closure_discard_param() {
        assert_parse_tree!(
            "{ _ => () }",
            Lambda [
                LeftBrace
                Params [
                    Param [ Underscore ]
                ]
                Arrow
                Unit [ LeftParen RightParen ]
                RightBrace
            ]
        );
    }

    #[test]
    fn test_parse_closure_named_param() {
        assert_parse_tree!(
            "{a = b => () }",
            Lambda [
                LeftBrace
                Params [
                    Param [
                        Named [ Ident("a") Eq Ident("b") ]
                    ]
                ]
                Arrow
                Unit [ LeftParen RightParen ]
                RightBrace
            ]
        );
    }

    #[test]
    fn test_parse_args() {
        assert_parse_tree!(
            "f(a, b, c)",
            FuncCall [
                Ident("f")
                Args [
                    LeftParen
                    Ident("a")
                    Comma
                    Ident("b")
                    Comma
                    Ident("c")
                    RightParen
                ]
            ]
        );
    }

    #[test]
    fn test_parse_args_empty() {
        assert_parse_tree!(
            "f()",
            FuncCall [
                Ident("f")
                Args [ LeftParen RightParen ]
            ]
        );
    }

    #[test]
    fn test_parse_args_named() {
        assert_parse_tree!(
            "f(a : b)",
            FuncCall [
                Ident("f")
                Args [
                    LeftParen
                    Named [ Ident("a") Colon Ident("b") ]
                    RightParen
                ]
            ]
        );
    }

    #[test]
    fn test_parse_args_named_and_positional() {
        assert_parse_tree!(
            "f(a, b: c)",
            FuncCall [
                Ident("f")
                Args [
                    LeftParen
                    Ident("a")
                    Comma
                    Named [ Ident("b") Colon Ident("c") ]
                    RightParen
                ]
            ]
        );
    }

    #[test]
    fn test_parse_args_malformed() {
        assert_parse_tree!(
            r#"
            f(a, b, c
            1 + 2
            "#,
            FuncCall [
                Ident("f")
                Args [
                    LeftParen
                    Ident("a")
                    Comma
                    Ident("b")
                    Comma
                    Ident("c")
                    Error(E0009_ARGS_MISSING_COMMAS)
                    Binary [ Int("1") Plus Int("2") ]
                    Error(E0001_UNCLOSED_DELIMITER)
                ]
            ]
        );
    }

    #[test]
    fn receiver_is_separated_from_following_parameters() {
        assert_parse_tree!("impl Foo { fn f(self, x: Int) {} }",
            ImplBlock [
                ImplKW
                NamedType(Ident "Foo")
                LeftBrace
                FnItem [
                    FnKW
                    Ident("f")
                    Params [
                        LeftParen
                        Param(Ident "self")
                        Comma
                        Param [ ... ]
                        RightParen
                    ]
                    ...
                ]
                RightBrace
            ]
        );

        let missing_comma = test_parse("impl Foo { fn f(self x: Int) {} }");
        assert_eq!(missing_comma.errors().len(), 1, "{:#?}", missing_comma.errors());
    }

    #[test]
    fn test_parse_mut_param() {
        assert_parse_tree!(
            "{ mut a => }",
            Lambda [
                LeftBrace
                Params [
                    Param [ MutKW Ident("a") ]
                ]
                ...
            ]
        );
    }

    #[test]
    fn explicit_capture_lists_are_rejected() {
        let root = test_parse("{ |a| e => e }");
        let errors = root.errors();
        assert_eq!(errors.len(), 1);
        assert_eq!(
            errors[0].message,
            "explicit lambda capture lists are no longer supported; captures are implicit"
        );
    }

    #[test]
    fn test_parse_trailing_lambda() {
        assert_parse_tree!("foo() { x => x + 1 }",
            FuncCall [
                Ident("foo")
                Args [
                    LeftParen
                    RightParen
                    Lambda [
                        LeftBrace
                        Params [ Param(Ident "x") ]
                        Arrow
                        Binary [ Ident("x") Plus Int("1") ]
                        RightBrace
                    ]
                ]
            ]
        );
    }

    #[test]
    fn test_parse_trailing_lambda_and_args() {
        assert_parse_tree!("foo(1) { x => x + 1 }",
            FuncCall [
                Ident("foo")
                Args [
                    LeftParen
                    Int("1")
                    RightParen
                    Lambda [
                        LeftBrace
                        Params [ Param(Ident "x") ]
                        Arrow
                        Binary [ Ident("x") Plus Int("1") ]
                        RightBrace
                    ]
                ]
            ]
        );
    }

    #[test]
    fn test_parse_trailing_lambda_omit_parens() {
        assert_parse_tree!("foo { x => x + 1 }",
            FuncCall [
                Ident("foo")
                Args [
                    Lambda [
                        LeftBrace
                        Params [ Param(Ident "x") ]
                        Arrow
                        Binary [ Ident("x") Plus Int("1") ]
                        RightBrace
                    ]
                ]
            ]
        )
    }

    #[test]
    fn test_parse_args_with_named_positional_and_trailing_lambda() {
        assert_parse_tree!("foo(1, 2, a: 1, b: 1) { x => x + 1 }",
            FuncCall [
                Ident("foo")
                Args [
                    LeftParen
                    Int("1")
                    Comma
                    Int("2")
                    Comma
                    Named [ Ident("a") Colon Int("1") ]
                    Comma
                    Named [ Ident("b") Colon Int("1") ]
                    RightParen
                    Lambda [
                        LeftBrace
                        Params [ Param(Ident "x") ]
                        Arrow
                        Binary [ Ident("x") Plus Int("1") ]
                        RightBrace
                    ]
                ]
            ]
        )
    }

    #[test]
    fn test_parse_fn_item() {
        assert_parse_tree!("fn add<T>(a: T, b: T) -> T { a + b }",
            FnItem [
                FnKW
                Ident("add")
                TypeParams [ Lt TypeParam(Ident "T") Gt ]
                Params [
                    LeftParen
                    Param [ Ident("a") Colon NamedType(Ident "T") ]
                    Comma
                    Param [ Ident("b") Colon NamedType(Ident "T") ]
                    RightParen
                ]
                ThinArrow
                NamedType(Ident "T")
                CodeBlock [
                    ...
                ]
            ]
        );
    }
}
