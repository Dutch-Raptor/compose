//! Binding, destructuring, reassignment, and match-pattern grammar.

use crate::kind::SyntaxKind;
use crate::parser::expressions::code_expression;
use crate::parser::{ExprContext, expressions};
use crate::parser::{Parsed, Parser, Repeat, Separator};
use crate::precedence::Precedence;
use crate::set;
use crate::set::syntax_set;
use compose_error_codes::E0311_MATCH_ARM_PATTERNS_BIND_DIFFERENT_VARIABLES;
use compose_utils::trace_fn;
use ecow::eco_format;
use itertools::Itertools;
use std::collections::HashSet;
use std::mem;

/// Parses a match expression, including alternatives that share one arm body.
pub fn match_expr(p: &mut Parser) {
    trace_fn!("parse_match");
    let m = p.marker();
    p.assert(SyntaxKind::MatchKW);

    let wrapped = p.eat_if(SyntaxKind::LeftParen);
    if !wrapped {
        p.insert_error_here("condition expressions require parentheses")
            .with_label_message("Expected an opening `(` before the condition");

        p.recover_until(syntax_set!(LeftBrace));

        // Preserve the arm block instead of consuming it as part of the subject.
        return;
    }

    code_expression(p);
    p.expect_closing_delimiter(m, SyntaxKind::RightParen);

    let open_marker = p.marker();
    p.expect(SyntaxKind::LeftBrace);

    let mut arms = Repeat::separated(
        syntax_set!(RightBrace),
        "a match arm",
        Separator::comma("expected a comma between match arms"),
    );
    while let Some(p) = &mut arms.next(p) {
        let arm_m = p.marker();

        let mut first_bindings = HashSet::new();
        let _ = pattern(p, false, false, &mut first_bindings);
        while p.eat_if(SyntaxKind::Pipe) {
            let mut current_bindings = HashSet::new();
            let _ = pattern(p, false, false, &mut current_bindings);

            if current_bindings != first_bindings {
                insert_pattern_bindings_mismatch_error(
                    p,
                    &mut first_bindings,
                    &mut current_bindings,
                );
            }
        }

        if p.eat_if(SyntaxKind::IfKW) {
            code_expression(p);
        }

        if !p.eat_if(SyntaxKind::Arrow) {
            p.insert_error_here("expected `=>` in match arm")
                .with_label_message("expected `=>` here");

            if !p.at_set(set::EXPR) {
                // No expression can own this token, so consume it to guarantee progress.
                p.eat();
            }
            continue;
        }

        code_expression(p);

        p.wrap(arm_m, SyntaxKind::MatchArm);
    }

    p.expect_closing_delimiter(open_marker, SyntaxKind::RightBrace);

    p.wrap(m, SyntaxKind::MatchExpression)
}

/// Reports how one alternative's bindings differ from the first alternative.
fn insert_pattern_bindings_mismatch_error(
    p: &mut Parser,
    first_bindings: &mut HashSet<&str>,
    current_bindings: &mut HashSet<&str>,
) {
    let span = p.last_node().unwrap().span();

    let mut introduced = current_bindings.difference(first_bindings).peekable();
    let mut missing = first_bindings.difference(current_bindings).peekable();

    let mut diff_note = eco_format!("pattern bindings mismatch");

    if missing.peek().is_some() {
        diff_note.push_str(&eco_format!(
            "\n  - not bound here: `{}`",
            missing.join("`, `")
        ))
    }
    if introduced.peek().is_some() {
        diff_note.push_str(&eco_format!(
            "\n  - bound only here: `{}`",
            introduced.join("`, `")
        ));
    };

    p.insert_error_at(span, "patterns within a match arm have differing bindings")
        .with_code(&E0311_MATCH_ARM_PATTERNS_BIND_DIFFERENT_VARIABLES)
        .with_hint("all patterns joined with `|` must bind the same variables, because the arm body must work for every pattern")
        .with_hint(diff_note);
}

/// Parses a binding or reassignment pattern.
///
/// A token that starts no pattern is reported and left in place, so the outcome is
/// [`Parsed::Missing`]. A parenthesized group is reported and consumed as a whole.
pub(crate) fn pattern<'s>(
    p: &mut Parser<'s>,
    reassignment: bool,
    in_typed_pattern: bool,
    seen: &mut HashSet<&'s str>,
) -> Parsed {
    trace_fn!("parse_pattern");
    let start = p.start();
    match p.current() {
        // Literals
        SyntaxKind::Int | SyntaxKind::Float | SyntaxKind::Str | SyntaxKind::Bool => p.eat(),
        SyntaxKind::LeftParen if p.peek_at(SyntaxKind::RightParen) => {
            let m = p.marker();
            p.assert(SyntaxKind::LeftParen);
            p.assert(SyntaxKind::RightParen);
            p.wrap(m, SyntaxKind::Unit);
        }

        SyntaxKind::Underscore => p.eat(),
        SyntaxKind::LeftBracket => destructure_array(p, seen),
        SyntaxKind::LeftBrace => destructure_map(p, seen),
        _ => pattern_leaf(p, seen, reassignment, in_typed_pattern),
    }
    p.finish(start)
}

/// Parses a brace-delimited named destructuring pattern.
fn destructure_map<'s>(p: &mut Parser<'s>, seen: &mut HashSet<&'s str>) {
    trace_fn!("parse_destructure_map");
    let m = p.marker();
    p.assert(SyntaxKind::LeftBrace);

    let mut sink = false;
    let mut items = Repeat::separated(
        syntax_set!(RightBrace),
        "a destructuring item",
        Separator::comma("expected a comma between destructuring items"),
    );
    while let Some(p) = &mut items.next(p) {
        // The list reports or leaves a token that starts no item.
        if p.at_set(set::DESTRUCTURING_ITEM) {
            let _ = destructuring_item(p, seen, &mut sink);
        }
    }

    p.expect_closing_delimiter(m, SyntaxKind::RightBrace);

    p.wrap(m, SyntaxKind::Destructuring);
}

/// Parses a bracket-delimited positional destructuring pattern.
fn destructure_array<'s>(p: &mut Parser<'s>, seen: &mut HashSet<&'s str>) {
    trace_fn!("parse_destructure_array");

    let m = p.marker();
    p.assert(SyntaxKind::LeftBracket);

    let mut sink = false;
    let mut items = Repeat::separated(
        syntax_set!(RightBracket),
        "a destructuring item",
        Separator::comma("expected a comma between destructuring items"),
    );
    while let Some(p) = &mut items.next(p) {
        // The list reports or leaves a token that starts no item.
        if p.at_set(set::DESTRUCTURING_ITEM) {
            let _ = destructuring_item(p, seen, &mut sink);
        }
    }

    p.expect_closing_delimiter(m, SyntaxKind::RightBracket);

    p.wrap(m, SyntaxKind::Destructuring);
}

/// Parses one destructuring item and enforces the single-spread invariant.
fn destructuring_item<'s>(
    p: &mut Parser<'s>,
    seen: &mut HashSet<&'s str>,
    sink: &mut bool,
) -> Parsed {
    let start = p.start();
    let m = p.marker();

    if p.eat_if(SyntaxKind::Dots) {
        if p.at_set(set::PATTERN_LEAF) {
            pattern_leaf(p, seen, false, false);
        }
        p.wrap(m, SyntaxKind::Spread);
        if mem::replace(sink, true) {
            p.convert_to_error(
                m,
                "duplicate spread operator (`..`) in destructuring pattern",
            );
        }
        return p.finish(start);
    }

    let _ = pattern(p, false, false, seen);

    if p.eat_if(SyntaxKind::Colon) {
        let _ = pattern(p, true, false, seen);

        if p[m].kind() != SyntaxKind::Ident {
            p.expected_at(m, "identifier after `:` in destructuring pattern")
        }

        p.wrap(m, SyntaxKind::Named)
    }
    p.finish(start)
}

/// Parses one identifier-like pattern leaf and records duplicate bindings.
fn pattern_leaf<'s>(
    p: &mut Parser<'s>,
    seen: &mut HashSet<&'s str>,
    reassignment: bool,
    in_typed_pattern: bool,
) {
    trace_fn!("parse_pattern_leaf");
    if p.current().is_keyword() {
        p.current_expected("pattern");
        p.eat();
        return;
    } else if p.at(SyntaxKind::LeftParen) {
        // Parenthesized patterns do not exist; consume the group so the rule around the
        // pattern continues after it.
        p.unexpected_group("expected a pattern");
        return;
    } else if !p.at_set(set::PATTERN_LEAF) {
        p.insert_error_here("expected a pattern");
        return;
    }

    if p.eat_if(SyntaxKind::Underscore) {
        return;
    }

    let m = p.marker();
    let mut binding_text = p.current_text();

    // Parse a full atomic expression, even though we only care about an identifier.
    // This way the entire expression can be marked as an error if it is not.
    expressions::code_expr_prec(p, ExprContext::AtomicExpr, Precedence::Lowest);

    let last_node = p.last_node().expect("was just parsed");
    let mut span = last_node.span();
    let last_kind = last_node.kind();

    if !reassignment && last_node.kind() != SyntaxKind::Ident {
        p.insert_error_at(span, "pattern leaf must be an identifier or `_`")
            .with_label_message("expected this to be an identifier");
        return;
    }

    // Do not allow nested typed bindings
    let at_typed_binding =
        last_kind == SyntaxKind::Ident && p.at_set(set::PATTERN) && !in_typed_pattern;

    if at_typed_binding {
        binding_text = p.current_text();
        span = p.current_span();

        let _ = pattern(p, reassignment, true, seen);
        p.wrap(m, SyntaxKind::TypedPattern);
    }

    if !seen.insert(binding_text) && reassignment {
        p.insert_error_at(span, "duplicate binding")
            .with_label_message("this binding already appears in this pattern");
    }
}

#[cfg(test)]
mod tests {
    use crate::{SyntaxKind, assert_parse_tree};
    use compose_error_codes::E0311_MATCH_ARM_PATTERNS_BIND_DIFFERENT_VARIABLES;

    #[test]
    fn match_arm_with_a_parenthesized_pattern_terminates() {
        let errors = crate::test_utils::assert_recovers("match (x) { (a) => 1 }");
        assert_eq!(errors[0].message, "expected a pattern");
    }

    #[test]
    fn array_destructuring_with_a_parenthesized_item_terminates() {
        let errors = crate::test_utils::assert_recovers("let [(a)] = b");
        assert_eq!(errors[0].message, "expected a pattern");
    }

    #[test]
    fn test_destructuring_underscore() {
        assert_parse_tree!("let _ = 2",
            LetBinding [ LetKW Underscore Eq Int("2") ]
        );
    }

    #[test]
    fn test_destructuring_array() {
        assert_parse_tree!("let [a, b, ..c] = 2",
            LetBinding [
                LetKW
                    Destructuring [
                        LeftBracket
                            Ident("a")
                            Comma
                            Ident("b")
                            Comma
                            Spread [ Dots Ident("c") ]
                        RightBracket
                    ]
                Eq
                Int("2")
            ]
        )
    }

    #[test]
    fn test_match_expression() {
        assert_parse_tree!(
            r#"
            match ([1, 2, 3]) {
                [] => "empty",
                [_, _, ..rest] if condition => 7,
                3 | 4 | 5 => 8,
            }
            "#,
            MatchExpression [
                MatchKW
                LeftParen
                Array [
                    LeftBracket
                    Int("1")
                    Comma
                    Int("2")
                    Comma
                    Int("3")
                    RightBracket
                ]
                RightParen
                LeftBrace
                MatchArm [
                    Destructuring [ LeftBracket RightBracket ]
                    Arrow
                    Str("\"empty\"")
                ]
                Comma
                MatchArm [
                    Destructuring [
                        LeftBracket
                        Underscore
                        Comma
                        Underscore
                        Comma
                        Spread [ Dots Ident("rest") ]
                        RightBracket
                    ]
                    IfKW
                    Ident("condition")
                    Arrow
                    Int("7")
                ]
                Comma
                MatchArm [
                    Int("3")
                    Pipe
                    Int("4")
                    Pipe
                    Int("5")
                    Arrow
                    Int("8")
                ]
                Comma
                RightBrace
            ]
        )
    }

    #[test]
    fn test_match_expression_different_bindings_within_arm_error() {
        assert_parse_tree!(
            r#"
            match (1) {
                x | y => x
            }"#,
            MatchExpression [
                MatchKW
                LeftParen
                Int("1")
                RightParen
                LeftBrace
                MatchArm [
                    Ident("x")
                    Pipe
                    Ident("y")
                    Error(E0311_MATCH_ARM_PATTERNS_BIND_DIFFERENT_VARIABLES)
                    Arrow
                    Ident("x")
                ]
                RightBrace
            ]
        )
    }

    #[test]
    fn missing_match_arm_comma_preserves_the_following_arm() {
        let tree = crate::test_utils::test_parse("match (1) { 1 => 1 2 => 2 }");
        let expression = tree
            .children()
            .find(|node| node.kind() == SyntaxKind::MatchExpression)
            .expect("match expression");

        assert_eq!(
            expression
                .children()
                .filter(|node| node.kind() == SyntaxKind::MatchArm)
                .count(),
            2
        );
        assert!(!tree.errors().is_empty());
    }
}
