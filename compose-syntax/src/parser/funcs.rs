use crate::kind::SyntaxKind;
use crate::parser::expressions::block;
use crate::parser::statements::code;
use crate::parser::ty::{parse_type, parse_type_args};
use crate::parser::{ExprContext, Parser};
use crate::parser::{expressions, pattern};
use crate::precedence::Precedence;
use crate::scanner::Delimiter;
use crate::set;
use crate::set::{ARG_RECOVER, syntax_set};
use compose_error_codes::E0009_ARGS_MISSING_COMMAS;
use compose_utils::trace_fn;
use std::collections::HashSet;

pub fn fn_item(p: &mut Parser) {
    fn_item_with_receiver(p, false);
}

pub fn fn_item_in_impl(p: &mut Parser) {
    fn_item_with_receiver(p, true);
}

fn fn_item_with_receiver(p: &mut Parser, allow_receiver: bool) {
    trace_fn!("fn_item");
    let m = p.before_doc_comments();

    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::FnKw);

    p.expect(SyntaxKind::Ident);

    if p.at(SyntaxKind::Lt) {
        parse_type_args(p);
    }

    let params_start_m = p.marker();
    if !p.expect(SyntaxKind::LeftParen) {
        p.wrap(m, SyntaxKind::FnItem);
        return;
    }

    while !p.current().is_terminator() {
        param(p, &mut HashSet::new(), false, allow_receiver);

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

    block(p);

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
        captures(p);
    }

    let mut seen = HashSet::new();

    let param_marker = p.marker();
    while !p.at_set(syntax_set!(Arrow, End)) {
        param(p, &mut seen, true, false);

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
            p[m].expected("identifier");
        }

        if had_modifiers {
            p[m_mods].convert_to_error("argument modifiers like `ref` and `mut` go before the expression in named arguments")
                    .with_label_message("help: move the modifiers to the right of the `=`");
        }

        expressions::code_expression(p);
        p.wrap(m, SyntaxKind::Named)
    }
}

fn captures(p: &mut Parser) -> bool {
    debug_assert!(p.at(SyntaxKind::Pipe), "Expected `|`");
    let mut okay = true;
    let m = p.marker();
    p.assert(SyntaxKind::Pipe);

    while !p.at_set(syntax_set!(Pipe, End)) {
        if !p.at_set(set::CAPTURE) {
            okay = false;
            p.unexpected("expected a capture declaration", None);
            continue;
        }

        capture(p);

        if !p.at_set(syntax_set!(Pipe, End)) {
            okay &= p.expect(SyntaxKind::Comma)
        }
    }

    okay &= p.expect_closing_delimiter(m, SyntaxKind::Pipe);

    p.wrap(m, SyntaxKind::CaptureList);

    okay
}

fn capture(p: &mut Parser) {
    let m = p.marker();

    p.eat_if(SyntaxKind::RefKW);
    p.eat_if(SyntaxKind::MutKW);

    let ident_m = p.marker();
    // Parse a full expression, even though we only care about an identifier.
    // This way the entire expression can be marked as an error if it is not.
    expressions::code_expr_prec(p, ExprContext::AtomicExpr, Precedence::Lowest);

    if p[ident_m].kind() != SyntaxKind::Ident {
        p.expected("an identifier");
    }

    p.wrap(m, SyntaxKind::Capture)
}

/// Parse closure parameters.
pub fn closure_params(p: &mut Parser) -> bool {
    let m = p.marker();
    let mut okay = true;
    let wrapped_in_parens = p.eat_if(SyntaxKind::LeftParen);

    let mut seen = HashSet::new();

    if !wrapped_in_parens {
        // Only allow one param if not wrapped
        param(p, &mut seen, true, false);
    } else {
        while !p.current().is_terminator() {
            if !p.at_set(set::PARAM) {
                p.unexpected("expected a param", None);
                okay = false;
                continue;
            }

            param(p, &mut seen, true, false);

            if !p.current().is_terminator() {
                okay &= p.expect_or_recover(SyntaxKind::Comma, ARG_RECOVER);
            }
        }
    }

    if !wrapped_in_parens && p.at(SyntaxKind::Comma) {
        p.insert_error_here("to have multiple parameters, wrap them in parentheses");
        p.recover_until(syntax_set!(RightParen, Arrow));
        okay = false;
    }

    if wrapped_in_parens {
        okay &= p.expect_closing_delimiter(m, SyntaxKind::RightParen);
    }
    p.wrap(m, SyntaxKind::Params);

    okay
}

fn param<'s>(
    p: &mut Parser<'s>,
    seen: &mut HashSet<&'s str>,
    optional_type_annotations: bool,
    allow_receiver: bool,
) {
    trace_fn!("parse_param");
    let m = p.marker();

    p.eat_if(SyntaxKind::RefKW);
    p.eat_if(SyntaxKind::MutKW);

    let pat_m = p.marker();

    pattern::pattern(p, false, false, seen);

    let at_type_annot = p.at(SyntaxKind::Colon);
    let is_receiver = allow_receiver && p[pat_m].text() == "self";
    if !at_type_annot && !optional_type_annotations && !is_receiver {
        p.insert_error_here("type annotations are required here");
    }

    if at_type_annot {
        p.assert(SyntaxKind::Colon);

        parse_type(p);
    }

    // Parse default parameters `a: int = 4`
    if p.eat_if(SyntaxKind::Eq) {
        expressions::code_expression(p);
        p.wrap(pat_m, SyntaxKind::Named)
    }

    p.wrap(m, SyntaxKind::Param)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_parse_tree;
    use compose_error_codes::E0001_UNCLOSED_DELIMITER;

    #[test]
    fn test_parse_lambda_multiple_params() {
        assert_parse_tree!(
            "{ a, b, c => a + b + c }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [ Ident("a") ]
                    Comma(",")
                    Param [ Ident("b") ]
                    Comma(",")
                    Param [ Ident("c") ]
                ]
                Arrow("=>")
                Binary [
                    Ident("a")
                    Plus("+")
                    Binary [
                        Ident("b")
                        Plus("+")
                        Ident("c")
                    ]
                ]
                RightBrace("}")
            ]
        );
    }

    #[test]
    fn test_parse_closure_single_param_parens() {
        assert_parse_tree!(
            "{ a => a }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [ Ident("a") ]
                ]
                Arrow("=>")
                Ident("a")
                RightBrace("}")
            ]
        );
    }

    #[test]
    fn test_parse_closure_discard_param() {
        assert_parse_tree!(
            "{ _ => () }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [ Underscore("_") ]
                ]
                Arrow("=>")
                Unit [
                    LeftParen("(")
                    RightParen(")")
                ]
                RightBrace("}")
            ]
        );
    }

    #[test]
    fn test_parse_closure_named_param() {
        assert_parse_tree!(
            "{a = b => () }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [
                        Named [ Ident("a") Eq("=") Ident("b") ]
                    ]
                ]
                Arrow("=>")
                Unit [
                    LeftParen("(")
                    RightParen(")")
                ]
                RightBrace("}")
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
                    LeftParen("(")
                    Ident("a")
                    Comma(",")
                    Ident("b")
                    Comma(",")
                    Ident("c")
                    RightParen(")")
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
                Args [
                    LeftParen("(")
                    RightParen(")")
                ]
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
                    LeftParen("(")
                    Named [ Ident("a") Colon(":") Ident("b") ]
                    RightParen(")")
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
                    LeftParen("(")
                    Ident("a")
                    Comma(",")
                    Named [ Ident("b") Colon(":") Ident("c") ]
                    RightParen(")")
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
                    LeftParen("(")
                    Ident("a")
                    Comma(",")
                    Ident("b")
                    Comma(",")
                    Ident("c")
                    Error(E0009_ARGS_MISSING_COMMAS)
                    Binary [
                        Int("1")
                        Plus("+")
                        Int("2")
                    ]
                ]
            ]
            Error(E0001_UNCLOSED_DELIMITER)
        );
    }

    #[test]
    fn test_parse_params_ref_mut_combinations() {
        assert_parse_tree!(
            "{ ref a => }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [
                        RefKW("ref")
                        Ident("a")
                    ]
                ]
                Arrow("=>")
                ...
            ]
        );

        assert_parse_tree!(
            "{ mut a => }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [
                        MutKW("mut")
                        Ident("a")
                    ]
                ]
                ...
            ]
        );

        assert_parse_tree!(
            "{ ref mut a => }",
            Lambda [
                LeftBrace("{")
                Params [
                    Param [
                        RefKW("ref")
                        MutKW("mut")
                        Ident("a")
                    ]
                ]
                ...
            ]
        );
    }

    #[test]
    fn test_parse_closure_with_capture_list() {
        assert_parse_tree!("{ |a, ref b, mut c, ref mut d| e => }",
            Lambda [
                LeftBrace("{")
                CaptureList [
                    Pipe("|")
                    Capture [ Ident("a") ]
                    Comma(",")
                    Capture [ RefKW("ref") Ident("b") ]
                    Comma(",")
                    Capture [ MutKW("mut") Ident("c") ]
                    Comma(",")
                    Capture [ RefKW("ref") MutKW("mut") Ident("d") ]
                    Pipe("|")
                ]
                Params [
                    Param [ Ident("e") ]
                ]
                Arrow("=>")
                ...
            ]
        );
    }

    #[test]
    fn test_parse_trailing_lambda() {
        assert_parse_tree!("foo() { x => x + 1 }",
            FuncCall [
                Ident("foo")
                Args [
                    LeftParen("(")
                    RightParen(")")
                    Lambda [
                        LeftBrace("{")
                        Params [
                            Param [ Ident("x") ]
                        ]
                        Arrow("=>")
                        Binary [
                            Ident("x")
                            Plus("+")
                            Int("1")
                        ]
                        RightBrace("}")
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
                    LeftParen("(")
                    Int("1")
                    RightParen(")")
                    Lambda [
                        LeftBrace("{")
                        Params [
                            Param [ Ident("x") ]
                        ]
                        Arrow("=>")
                        Binary [
                            Ident("x")
                            Plus("+")
                            Int("1")
                        ]
                        RightBrace("}")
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
                        LeftBrace("{")
                        Params [
                            Param [ Ident("x") ]
                        ]
                        Arrow("=>")
                        Binary [
                            Ident("x")
                            Plus("+")
                            Int("1")
                        ]
                        RightBrace("}")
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
                    LeftParen("(")
                    Int("1")
                    Comma(",")
                    Int("2")
                    Comma(",")
                    Named [ Ident("a") Colon(":") Int("1") ]
                    Comma(",")
                    Named [ Ident("b") Colon(":") Int("1") ]
                    RightParen(")")
                    Lambda [
                        LeftBrace("{")
                        Params [
                            Param [ Ident("x") ]
                        ]
                        Arrow("=>")
                        Binary [
                            Ident("x")
                            Plus("+")
                            Int("1")
                        ]
                        RightBrace("}")
                    ]
                ]
            ]
        )
    }

    #[test]
    fn test_parse_fn_item() {
        assert_parse_tree!("fn add<Foo<T>>(a: T, b: T) -> T { a + b }",
            FnItem [
                FnKw("fn")
                Ident("add")
                TypeArgs [
                    Lt("<")
                    Type [
                        Ident("Foo")
                        TypeArgs [
                            Lt("<")
                            Type [
                                Ident("T")
                            ]
                            Gt(">")
                        ]
                    ]
                    Gt(">")
                ]
                Params [
                    LeftParen("(")
                    Param [
                        Ident("a")
                        Colon(":")
                        Type [
                            Ident("T")
                        ]
                    ]
                    Comma(",")
                    Param [
                        Ident("b")
                        Colon(":")
                        Type [
                            Ident("T")
                        ]
                    ]
                    RightParen(")")
                ]
                ThinArrow("->")
                Type [
                    Ident("T")
                ]
                CodeBlock [
                    ...
                ]
            ]
        );
    }
}
