//! Executable statement lists and statement-only forms.
//!
//! This module owns sequencing and termination rules for function and block
//! bodies. Static declarations are delegated to `items` even when the language
//! permits those declarations inside a body.

use crate::fix::FixBuilder;
use crate::kind::SyntaxKind;
use crate::parser::expressions::{code_expr_prec, code_expression};
use crate::parser::items;
use crate::parser::ty::parse_type;
use crate::parser::{ExprContext, pattern};
use crate::parser::{Parsed, Parser, Repeat};
use crate::precedence::Precedence;
use crate::set::{ASSIGN_OP, MODULE_ITEMS, STATEMENT_ANCHORS, SyntaxSet, syntax_set};
use crate::{SyntaxNode, set};
use compose_error_codes::{
    E0003_EXPECTED_BINDING_AFTER_LET, E0006_UNTERMINATED_STATEMENT,
    E0007_MISSING_EQUALS_AFTER_LET_BINDING,
};
use compose_utils::trace_fn;
use ecow::eco_format;
use std::collections::HashSet;

/// Parses one executable statement without consuming its terminator.
pub(super) fn statement(p: &mut Parser) {
    trace_fn!("parse_statement");

    if p.at(SyntaxKind::LetKW) || (p.at(SyntaxKind::PubKW) && p.peek_at(SyntaxKind::LetKW)) {
        let_binding(p);
        return;
    }

    if p.at(SyntaxKind::BreakKW) {
        break_statement(p);
        return;
    }

    if p.at(SyntaxKind::ContinueKW) {
        continue_statement(p);
        return;
    }

    if p.at(SyntaxKind::ReturnKW) {
        return_statement(p);
        return;
    }

    let m = p.marker();

    code_expr_prec(p, ExprContext::Statement, Precedence::Lowest);

    if p.at_set(ASSIGN_OP) {
        trace_fn!("parse_statement: assignment");
        p.eat();

        code_expression(p);

        p.wrap(m, SyntaxKind::Assignment)
    }
}

/// Parses `continue` without consuming its statement terminator.
pub fn continue_statement(p: &mut Parser) {
    let m = p.marker();

    p.assert(SyntaxKind::ContinueKW);

    p.wrap(m, SyntaxKind::ContinueStatement);
}

/// Parses `return` and its optional value without consuming its terminator.
pub fn return_statement(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::ReturnKW);

    if p.at_set(set::EXPR) {
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::ReturnStatement)
}

/// Parses `break` and its optional value without consuming its terminator.
pub fn break_statement(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::BreakKW);

    if p.at_set(set::EXPR) {
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::BreakStatement)
}

/// Parses a `let` binding, including its optional type and initializer.
///
/// Missing bindings and `=` tokens produce recoverable diagnostics. The parser
/// leaves statement termination to [`code`].
pub fn let_binding(p: &mut Parser) {
    trace_fn!("parse_let_binding");
    let m = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::LetKW);

    let was_mut = p.eat_if(SyntaxKind::MutKW);

    if !p.at_set(set::PATTERN) {
        let got = p.current();

        let err = if got == SyntaxKind::Eq {
            p.insert_error_here("missing binding after `let`")
        } else {
            p.insert_error_here("expected a pattern after `let`")
        };

        err.with_code(&E0003_EXPECTED_BINDING_AFTER_LET)
            .with_label_message(eco_format!(
                "expected a pattern but found `{}`",
                got.descriptive_name()
            ))
            .with_hint(eco_format!(
                "write `let name = ...` or `let mut name = ...`"
            ));

        // Preserve the initializer boundary so the rest of the statement remains useful.
        p.recover_until(syntax_set!(Eq, End, LineBreak, RightBrace));
    } else {
        let _ = pattern::pattern(p, false, false, &mut HashSet::new());
    }

    if p.eat_if(SyntaxKind::Colon) {
        parse_type(p);
    }

    if p.eat_if(SyntaxKind::Eq) {
        code_expression(p);
    } else if p.at_set(set::ATOMIC_EXPR) && !p.had_leading_newline() {
        let pattern_text = p.last_text().to_owned();
        p.insert_error_before("expected `=` after binding name")
            .with_label_message("expected `=` here")
            .with_code(&E0007_MISSING_EQUALS_AFTER_LET_BINDING)
            .with_hint(eco_format!(
                "if you meant to initialize the binding, add `=`: `let {}{} = ...`",
                if was_mut { "mut " } else { "" },
                pattern_text,
            ))
            .with_hint(eco_format!(
                "if you meant to leave it uninitialized, add a semicolon: `let {pattern_text};`"
            ));

        // Parsing the value retains more source structure for the suggested `=` fix.
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::LetBinding)
}

/// Parses executable body contents until `end_set` without consuming the end.
///
/// Static items are valid in bodies and are delegated to `items`. Non-self-
/// terminating statements must end with `;`; a missing terminator produces an
/// insertion fix while retaining the following source for recovery.
pub fn code(p: &mut Parser, end_set: SyntaxSet) {
    let mut statements = Repeat::new(end_set, "a statement").anchored(STATEMENT_ANCHORS);
    while let Some(p) = &mut statements.next(p) {
        if p.eat_if(SyntaxKind::Semicolon) {
            continue;
        }

        trace_fn!("code", "loop at {:?}", p.current());
        // `pub let` is a binding, not an item; validation rejects its `pub`.
        let public_let = p.at(SyntaxKind::PubKW) && p.peek_at(SyntaxKind::LetKW);
        if p.at_set(MODULE_ITEMS) && !public_let {
            items::item(p);
            continue;
        }

        let start = p.start();
        statement(p);
        let outcome = p.finish(start);

        let last_node = p.last_node();
        let is_self_terminating = last_node.is_some_and(|node| {
            syntax_set!(ForLoop, WhileLoop, CodeBlock, Conditional, MatchExpression)
                .contains(node.kind())
        });

        if is_self_terminating || p.end() || p.at_set(end_set) || p.eat_if(SyntaxKind::Semicolon) {
            continue;
        }

        // A statement that already reported an error is not also missing its `;`.
        if matches!(outcome, Parsed::Recovered(_) | Parsed::Missing) {
            continue;
        }

        if p.had_leading_newline() || p.at(SyntaxKind::RightBrace) || p.at_set(STATEMENT_ANCHORS) {
            let stmt_span = p
                .last_node()
                .map(SyntaxNode::span)
                .expect("a node was just added");

            p.insert_error_before("expected a semicolon after a statement")
                .with_code(&E0006_UNTERMINATED_STATEMENT)
                .with_fix(
                    FixBuilder::new("write a semicolon to terminate this statement", stmt_span)
                        .insert_after(&stmt_span, ";")
                        .build(),
                )
                .with_label_message("help: insert a semicolon here");
        } else {
            // A token on the same line that cannot start a statement is more likely stray
            // than the next statement, so it is reported instead of a missing `;`.
            let found = p.current().descriptive_name();
            p.insert_error_here("expected a semicolon after a statement")
                .with_code(&E0006_UNTERMINATED_STATEMENT)
                .with_label_message(eco_format!("expected `;`, found `{found}`"));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_utils::*;

    #[test]
    fn test_parse_let_binding() {
        assert_parse_tree!("let x = 1;",
            LetBinding [ LetKW Ident("x") Eq Int("1") ]
            Semicolon
        );
    }

    #[test]
    fn test_parse_let_mut_binding() {
        assert_parse_tree!("let mut x = 1;",
            LetBinding [
                LetKW
                MutKW
                Ident("x")
                Eq
                Int("1")
            ]
            Semicolon
        );
    }

    #[test]
    fn test_parse_let_binding_uninitialized() {
        assert_parse_tree!("let x;",
            LetBinding [ LetKW Ident("x") ]
            Semicolon
        );
    }

    #[test]
    fn test_parse_assignment() {
        assert_parse_tree!("x = 1;",
            Assignment [ Ident("x") Eq Int("1") ]
            Semicolon
        );
    }

    #[test]
    fn test_parse_statements() {
        let inputs = &[
            // Semicolons and newlines
            r#"
            let x = 1;
            x += x * 2;
            let y = x;
            "#,
            // semicolons
            r#"
            let x = 1; x += x * 2; let y = x;
            "#,
        ];

        for input in inputs {
            assert_parse_tree!(input,
                LetBinding [ LetKW Ident("x") Eq Int("1") ]
                Semicolon
                Assignment [
                    Ident("x")
                    PlusEq
                    Binary [ Ident("x") Star Int("2") ]
                ]
                Semicolon
                LetBinding [ LetKW Ident("y") Eq Ident("x") ]
                Semicolon
            );
        }
    }

    #[test]
    fn test_parse_statements_unterminated() {
        assert_parse_tree!("let x = 1 x += x * 2 let y = x",
            LetBinding [ LetKW Ident("x") Eq Int("1") ]
            Error(E0006_UNTERMINATED_STATEMENT)
            Assignment [
                Ident("x")
                PlusEq
                Binary [ Ident("x") Star Int("2") ]
            ]
            Error(E0006_UNTERMINATED_STATEMENT)
            LetBinding [ LetKW Ident("y") Eq Ident("x") ]
        );
    }

    #[test]
    fn test_parse_let_with_ty() {
        assert_parse_tree!("let x: i32 = 1;",
            LetBinding [
                LetKW
                Ident("x")
                Colon
                NamedType(Ident "i32")
                Eq
                Int("1")
            ]
            Semicolon
        );
    }

    #[test]
    fn test_parse_let_with_generic_ty() {
        assert_parse_tree!("let xs: Array<Int> = [];",
            LetBinding [
                LetKW
                Ident("xs")
                Colon
                NamedType [
                    Ident("Array")
                    TypeArgs [ Lt NamedType(Ident "Int") Gt ]
                ]
                Eq
                Array [ LeftBracket RightBracket ]
            ]
            Semicolon
        );
    }
}
