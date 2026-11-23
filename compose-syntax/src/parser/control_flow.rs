//! Conditional and loop grammar, including control-flow-specific recovery.

use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::parser::expressions::code_expression;
use crate::parser::pattern::pattern;
use crate::parser::statements::{code, statement};
use crate::set;
use crate::set::syntax_set;
use compose_error_codes::E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES;
use compose_utils::trace_fn;
use std::collections::HashSet;

/// Parses an `if` expression and its ordered `else if`/`else` branches.
pub(crate) fn conditional(p: &mut Parser) {
    trace_fn!("parse_conditional");
    let m = p.marker();
    p.assert(SyntaxKind::IfKW);

    condition(p);

    if !parse_control_flow_block(p, ControlFlow::If) {
        p.wrap(m, SyntaxKind::Conditional);
        return;
    }

    while p.at(SyntaxKind::ElseKW) {
        trace_fn!("parse_else_maybe_if");
        let else_marker = p.marker();
        p.assert(SyntaxKind::ElseKW);
        if p.eat_if(SyntaxKind::IfKW) {
            trace_fn!("parse_else_if");
            condition(p);

            if !parse_control_flow_block(p, ControlFlow::If) {
                p.wrap(m, SyntaxKind::Conditional);
                return;
            }
            p.wrap(else_marker, SyntaxKind::ConditionalAlternate);
            continue;
        } else if !parse_control_flow_block(p, ControlFlow::Else) {
            p.wrap(m, SyntaxKind::Conditional);
            return;
        } else {
            p.wrap(else_marker, SyntaxKind::ConditionalElse);
        }
    }

    p.wrap(m, SyntaxKind::Conditional);
}

/// Parses a `while` loop with its condition and body.
pub fn while_loop(p: &mut Parser) {
    trace_fn!("parse_while_loop");
    let m = p.marker();
    p.assert(SyntaxKind::WhileKW);

    condition(p);

    parse_control_flow_block(p, ControlFlow::While);
    p.wrap(m, SyntaxKind::WhileLoop);
}

/// Parses a `for` loop with its binding pattern, iterable, and body.
pub fn for_loop(p: &mut Parser) {
    trace_fn!("parse_for_loop");
    let m = p.marker();
    p.assert(SyntaxKind::ForKW);

    let wrapped = p.eat_if(SyntaxKind::LeftParen);

    if !wrapped {
        p.insert_error_here("for loop patterns require parentheses")
            .with_label_message("Expected an opening `(` after the `for` keyword");
    }

    let _ = pattern(p, true, false, &mut HashSet::new());

    p.expect(SyntaxKind::InKW);

    code_expression(p);

    if wrapped {
        p.expect_closing_delimiter(m, SyntaxKind::RightParen);
    }

    parse_control_flow_block(p, ControlFlow::For);

    p.wrap(m, SyntaxKind::ForLoop);
}

/// Parses the parenthesized condition shared by `if` and `while`.
fn condition(p: &mut Parser) {
    trace_fn!("parse_condition");
    let m = p.marker();

    let wrapped = p.eat_if(SyntaxKind::LeftParen);
    if !wrapped {
        p.insert_error_here("condition expressions require parentheses")
            .with_label_message("Expected an opening `(` before the condition");

        p.recover_until(syntax_set!(LeftBrace));

        // Without the opening delimiter, continuing expression parsing can consume
        // the body. Preserve that body for the control-flow parser instead, and keep
        // the condition node so its error stands for the missing condition.
        p.wrap(m, SyntaxKind::Condition);
        return;
    }

    code_expression(p);

    p.expect_closing_delimiter(m, SyntaxKind::RightParen);

    p.wrap(m, SyntaxKind::Condition);
}

#[derive(Debug, Clone, Copy)]
/// Construct whose body is being parsed, used to tailor missing-brace diagnostics.
enum ControlFlow {
    If,
    While,
    For,
    Else,
}

/// Parses one braced body, recovering a missing brace when a statement follows.
fn parse_control_flow_block(p: &mut Parser, flow: ControlFlow) -> bool {
    trace_fn!("parse_control_flow_block");
    let open_delim = p.marker();
    if !p.eat_if(SyntaxKind::LeftBrace) {
        err_missing_braces(p, flow);

        if !p.at_set(set::STMT) {
            recover_invalid_control_flow_block(p);
            p.wrap(open_delim, SyntaxKind::CodeBlock);
            return false;
        }

        // Without an opening brace there is no closing brace to look for: the body is
        // the single statement that follows, and any later `}` belongs to an
        // enclosing block.
        statement(p);
        p.eat_if(SyntaxKind::Semicolon);
        p.wrap(open_delim, SyntaxKind::CodeBlock);
        return true;
    }
    code(p, syntax_set!(RightBrace));
    p.expect_closing_delimiter(open_delim, SyntaxKind::RightBrace);
    p.wrap(open_delim, SyntaxKind::CodeBlock);

    true
}

/// Skips a body that cannot be recovered as a statement without consuming its owner.
fn recover_invalid_control_flow_block(p: &mut Parser<'_>) {
    p.recover_until(syntax_set!(RightBrace, End, ElseKW));
    p.eat_if(SyntaxKind::RightBrace);
    while p.eat_if(SyntaxKind::ElseKW) {
        p.recover_until(syntax_set!(RightBrace, End));
    }
}

/// Emits the body-delimiter diagnostic appropriate to one control-flow construct.
fn err_missing_braces(p: &mut Parser, flow: ControlFlow) {
    match flow {
        ControlFlow::If => {
            p.insert_error_before("if expression bodies require braces")
                .with_label_message("Expected an opening `{` after this condition")
                .with_code(&E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES)
                .with_hint("surround the `if` body with `{}` to define a block");
        }
        ControlFlow::Else => {
            p.insert_error_before("else expression bodies require braces")
                .with_label_message("Expected an opening `{` after `else`")
                .with_code(&E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES)
                .with_hint("surround the `else` body with `{}` to define a block");
        }
        ControlFlow::While => {
            p.insert_error_before("while expression bodies require braces")
                .with_label_message("Expected an opening `{` after this condition")
                .with_hint("surround the `while` body with `{}` to define a block");
        }
        ControlFlow::For => {
            p.insert_error_before("for expression bodies require braces")
                .with_label_message("Expected an opening `{` after the iterable")
                .with_hint("surround the `for` body with `{}` to define a block");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_utils::*;

    #[test]
    fn test_parse_while() {
        assert_parse_tree!(
            r#"
            while (true) {
                do_thing();
            }
            "#,
            WhileLoop [
                WhileKW
                Condition [ LeftParen Bool("true") RightParen ]
                CodeBlock [
                    LeftBrace
                    FuncCall [
                        Ident("do_thing")
                        Args [ LeftParen RightParen ]
                    ]
                    Semicolon
                    RightBrace
                ]
            ]
        );
    }

    #[test]
    fn test_parse_if() {
        assert_parse_tree!(
            r#"
            if (true) {
                do_thing();
            }
            "#,
            Conditional [
                IfKW
                Condition [ LeftParen Bool("true") RightParen ]
                CodeBlock [...]
            ]
        );
    }

    #[test]
    fn test_if_missing_braces_reports_error() {
        assert_parse_tree!(r#"
            if (true)
                do_thing();
            "#,
            Conditional [
                IfKW
                Condition [ ... ]
                CodeBlock [
                    Error(E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES)
                    FuncCall [
                        Ident("do_thing")
                        Args [ LeftParen RightParen ]
                    ]
                    Semicolon
                ]
            ]
        );
    }

    #[test]
    fn test_if_missing_braces_leaves_enclosing_block_intact() {
        assert_parse_with_errors(
            r#"
            fn main() {
                if (true) println("yes");
                println("after");
            }
            "#,
            &[E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES],
        );

        assert_parse_tree!(r#"
            {
                if (true) do_thing();
                do_other();
            }
            "#,
            CodeBlock [
                LeftBrace
                Conditional [
                    IfKW
                    Condition [ ... ]
                    CodeBlock [
                        Error(E0005_IF_EXPRESSION_BODIES_REQUIRE_BRACES)
                        FuncCall [ ... ]
                        Semicolon
                    ]
                ]
                FuncCall [
                    Ident("do_other")
                    Args [ LeftParen RightParen ]
                ]
                Semicolon
                RightBrace
            ]
        );
    }

    #[test]
    fn test_if_else_if_else_chain() {
        assert_parse_tree!(r#"
            if (cond1) {
                do_one();
            } else if (cond2) {
                do_two();
            } else {
                do_fallback();
            }
            "#,
            Conditional [
                IfKW
                Condition [ LeftParen Ident("cond1") RightParen ]
                CodeBlock [...]
                ConditionalAlternate [
                    ElseKW
                    IfKW
                    Condition [ LeftParen Ident("cond2") RightParen ]
                    CodeBlock [...]
                ]
                ConditionalElse [
                    ElseKW
                    CodeBlock [...]
                ]
            ]
        );
    }
}
