//! Function, interface-method, parameter, and closure grammar.

use crate::kind::SyntaxKind;
use crate::parser::expressions::block;
use crate::parser::statements::code;
use crate::parser::ty::{Bounds, parse_type, parse_type_params};
use crate::parser::{Parsed, Parser, Repeat, Separator};
use crate::parser::{expressions, pattern};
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
}

pub fn fn_item(p: &mut Parser, receivers: Receivers, implementation: ImplementedFn) {
    trace_fn!("fn_item");
    let m = p.before_doc_comments();

    p.eat_if(SyntaxKind::PubKW);
    p.eat_if(SyntaxKind::ConcreteKW);
    // Callers dispatch on `pub` and `concrete` too, so `fn` may still be missing here.
    p.expect(SyntaxKind::FnKW);

    p.expect(SyntaxKind::Ident);

    if p.at(SyntaxKind::Lt) {
        parse_type_params(p, Bounds::Optional);
    }

    let params_start_m = p.marker();
    let Some(params_group) = p.expect_open(SyntaxKind::LeftParen) else {
        p.wrap(m, SyntaxKind::FnItem);
        return;
    };

    let mut seen = HashSet::new();
    let separator = Separator::comma("expected a comma between the function arguments")
        .with_code(&E0009_ARGS_MISSING_COMMAS);

    if receivers.allows_receiver() && p.current_ident() == Some("self") {
        let self_m = p.marker();
        p.expect(SyntaxKind::Ident);
        p.wrap(self_m, SyntaxKind::Param);
        if !p.current().is_terminator() && !p.eat_if(separator.kind()) {
            separator.insert_missing(p);
        }
    }

    let mut params = Repeat::separated(syntax_set!(RightParen), "a function parameter", separator);
    while let Some(p) = &mut params.next(p) {
        // `param` leaves a token that cannot start a pattern, such as `?`, in place;
        // the list consumes it.
        let _ = param(p, &mut seen, TypeAnnotations::Required);
    }

    p.close(params_group);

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

    if let Some(group) = p.open_if(SyntaxKind::LeftParen) {
        let mut args = Repeat::separated(
            syntax_set!(RightParen),
            "an argument",
            Separator::comma("expected a comma between the function arguments")
                .with_code(&E0009_ARGS_MISSING_COMMAS),
        );
        while let Some(p) = &mut args.next(p) {
            arg(p);
        }

        p.close(group);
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

    let group = p.open(SyntaxKind::LeftBrace);

    if p.at(SyntaxKind::Pipe) {
        p.insert_error_here(
            "explicit lambda capture lists are no longer supported; captures are implicit",
        );
        p.assert(SyntaxKind::Pipe);
        p.recover_until(syntax_set!(Pipe));
        p.expect(SyntaxKind::Pipe);
    }

    let mut seen = HashSet::new();

    let param_marker = p.marker();
    let mut params = Repeat::separated(
        syntax_set!(Arrow, RightBrace),
        "a lambda parameter",
        Separator::comma("expected a comma between the function parameters"),
    );
    while let Some(p) = &mut params.next(p) {
        let _ = param(p, &mut seen, TypeAnnotations::Optional);
    }

    p.wrap(param_marker, SyntaxKind::Params);

    p.expect(SyntaxKind::Arrow);

    if p.end() {
        p.insert_error_here("lambda body cannot be empty");
    }

    code(p, syntax_set!(RightBrace));

    p.close(group);

    p.wrap(m, SyntaxKind::Lambda)
}

fn arg(p: &mut Parser) {
    let m_mods = p.marker();

    let mut had_modifiers = false;
    had_modifiers |= p.eat_if(SyntaxKind::RefKW);
    had_modifiers |= p.eat_if(SyntaxKind::MutKW);

    let m = p.marker();
    // `name = value` reads as the named argument `name: value`; validation reports the
    // `=`. Any other assignment stays an assignment in an expression context.
    let equals = p.at(SyntaxKind::Ident) && p.peek_at(SyntaxKind::Eq);
    if equals {
        p.eat();
    } else {
        expressions::code_expression(p);
    }

    if p.eat_if(SyntaxKind::Colon) || (equals && p.eat_if(SyntaxKind::Eq)) {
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
    // A method's receiver is parsed before its parameter list, so `self` here is never one.
    // It stays the parameter's name, so the body's uses of it bind to the parameter.
    let misplaced_receiver = (p.current_ident() == Some("self")).then(|| p.current_span());

    let _ = pattern::pattern(p, false, false, seen);

    if let Some(receiver) = misplaced_receiver {
        p.insert_error_at(receiver, "only a method's first parameter can be `self`");
    } else if type_annotation_ctx.require_type_annotations() && !p.at(SyntaxKind::Colon) {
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
    use crate::test_utils::{test_parse, test_parse_module};
    use compose_error_codes::E0001_UNCLOSED_DELIMITER;

    #[test]
    fn self_outside_the_receiver_position_is_one_error() {
        for text in [
            "fn f(self) {}",
            "fn f(self: Int) {}",
            "fn f() { { self => 1 } }",
            "impl C { fn m(a: Int, self) {} }",
        ] {
            let errors = test_parse_module(text).errors();
            let messages: Vec<_> = errors.iter().map(|error| error.message.as_str()).collect();
            assert_eq!(
                messages,
                ["only a method's first parameter can be `self`"],
                "{text}"
            );
        }
        assert!(
            test_parse_module("impl C { fn m(self, a: Int) {} }")
                .errors()
                .is_empty()
        );
    }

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
    fn an_unclosed_argument_list_ends_before_a_line_at_its_indentation() {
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
                    Error(E0001_UNCLOSED_DELIMITER)
                ]
            ]
            Binary [ Int("1") Plus Int("2") ]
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
        assert_eq!(
            missing_comma.errors().len(),
            1,
            "{:#?}",
            missing_comma.errors()
        );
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
