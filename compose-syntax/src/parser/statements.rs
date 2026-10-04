use crate::fix::FixBuilder;
use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::parser::classes::class_decl;
use crate::parser::expressions::{code_expr_prec, code_expression};
use crate::parser::funcs::{fn_item, interface_decl};
use crate::parser::implementations::impl_block;
use crate::parser::ty::parse_type;
use crate::parser::{ExprContext, pattern};
use crate::precedence::Precedence;
use crate::set::{ASSIGN_OP, MODULE_ITEMS, SyntaxSet, syntax_set};
use crate::{SyntaxNode, set};
use compose_error_codes::{
    E0003_EXPECTED_BINDING_AFTER_LET, E0006_UNTERMINATED_STATEMENT,
    E0007_MISSING_EQUALS_AFTER_LET_BINDING,
};
use compose_utils::trace_fn;
use ecow::eco_format;
use std::collections::HashSet;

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

pub(super) fn item(p: &mut Parser) {
    trace_fn!("parse_item");
    let declaration_kind = if p.at(SyntaxKind::PubKW) {
        p.peeker()
            .find(|kind| !kind.is_trivia())
            .unwrap_or(SyntaxKind::End)
    } else {
        p.current()
    };
    if declaration_kind == SyntaxKind::ModKW {
        module_decl(p);
        return;
    }
    if declaration_kind == SyntaxKind::UseKW {
        use_decl(p);
        return;
    }
    if declaration_kind == SyntaxKind::InterfaceKW {
        crate::parser::funcs::interface_decl(p);
        return;
    }

    if declaration_kind == SyntaxKind::FnKW {
        fn_item(p);
        return;
    }

    if declaration_kind == SyntaxKind::ClassKW {
        class_decl(p);
        return;
    }

    if p.at(SyntaxKind::ImplKW) {
        impl_block(p);
        return;
    }

    statement(p);
}

fn module_decl(p: &mut Parser) {
    let m = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::ModKW);
    p.expect(SyntaxKind::Ident);
    if p.at(SyntaxKind::LeftBrace) {
        let open = p.marker();
        p.assert(SyntaxKind::LeftBrace);

        module_contents(p, syntax_set!(RightBrace));

        p.expect_closing_delimiter(open, SyntaxKind::RightBrace);

        p.wrap(open, SyntaxKind::ModuleContents);
    } else {
        p.expect(SyntaxKind::Semicolon);
    }
    p.wrap(m, SyntaxKind::ModuleDecl);
}

/// Parse the contents of a module. A module consists of static items
///
/// An item is:
///   - A function declaration
///   - An interface declaration or implementation
///   - A class of class implementation
///   - A use statement.
///   - A module
pub fn module_contents(p: &mut Parser, end_set: SyntaxSet) {
    while !p.end() && !p.at_set(end_set) {
        if p.eat_if(SyntaxKind::Semicolon) {
            continue;
        }

        parse_module_item(p);
    }
}

fn parse_module_item(p: &mut Parser) {
    let declaration_kind = if p.at(SyntaxKind::PubKW) {
        p.peek()
    } else {
        p.current()
    };

    match declaration_kind {
        SyntaxKind::ModKW => module_decl(p),
        SyntaxKind::UseKW => use_decl(p),
        SyntaxKind::InterfaceKW => interface_decl(p),
        SyntaxKind::FnKW => fn_item(p),
        SyntaxKind::ClassKW => class_decl(p),
        SyntaxKind::ImplKW => impl_block(p),
        _ => {
            p.unexpected("a module item", Some(MODULE_ITEMS));
        }
    }
}

fn use_decl(p: &mut Parser) {
    let m = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::UseKW);
    use_tree(p, 0);
    p.expect(SyntaxKind::Semicolon);
    p.wrap(m, SyntaxKind::UseDecl);
}

fn use_tree(p: &mut Parser, depth: usize) {
    let m = p.marker();
    if depth >= 256 {
        p.insert_error_here("import tree nesting exceeds 256 levels");
        recover_import(p);
        p.wrap(m, SyntaxKind::UseTreeLeaf);
        return;
    }

    if p.at(SyntaxKind::LeftBrace) {
        use_tree_group(p, depth + 1);
        return;
    }

    if import_group_end(p) {
        // `expect(Ident)` can mark a keyword token as erroneous. Keep a
        // following declaration's header intact and put the error in this tree.
        p.insert_error_here("expected an import name");
        p.wrap(m, SyntaxKind::UseTreeLeaf);
        return;
    }

    if !p.expect(SyntaxKind::Ident) {
        recover_import(p);
        p.wrap(m, SyntaxKind::UseTreeLeaf);
        return;
    }

    if p.eat_if(SyntaxKind::ColonColon) {
        use_tree(p, depth + 1);
        p.wrap(m, SyntaxKind::UseTreePath);
        return;
    }

    if p.eat_if(SyntaxKind::AsKW) {
        if import_group_end(p) {
            p.insert_error_here("expected an alias after `as`");
        } else if !p.expect(SyntaxKind::Ident) {
            recover_import(p);
        }
    }
    p.wrap(m, SyntaxKind::UseTreeLeaf);
}

// Recovery leaves separators and enclosing delimiters for their owning parser.
// Item starters also protect declarations after an unfinished import group.
fn recover_import(p: &mut Parser<'_>) {
    while !import_group_end(p) && !p.at(SyntaxKind::Comma) {
        p.eat();
    }
}

fn import_group_end(p: &Parser<'_>) -> bool {
    p.current().is_terminator()
        || matches!(
            p.current(),
            SyntaxKind::FnKW
                | SyntaxKind::ClassKW
                | SyntaxKind::ImplKW
                | SyntaxKind::InterfaceKW
                | SyntaxKind::ModKW
                | SyntaxKind::UseKW
                | SyntaxKind::PubKW
                | SyntaxKind::LetKW
        )
}

/// Parses a group at the supplied tree depth, including its braces.
fn use_tree_group(p: &mut Parser<'_>, depth: usize) {
    let m = p.marker();
    p.assert(SyntaxKind::LeftBrace);

    while !import_group_end(p) {
        let start = p.current_end();

        use_tree(p, depth);

        if p.current_end() == start && !import_group_end(p) && !p.at(SyntaxKind::Comma) {
            p.unexpected("expected an explicit import path", None);
        }

        if !import_group_end(p) && !p.eat_if(SyntaxKind::Comma) {
            p.insert_error_before("expected a comma between the imported items")
                .with_label_message("help: insert a comma here");
        }
    }

    p.expect_closing_delimiter(m, SyntaxKind::RightBrace);
    p.wrap(m, SyntaxKind::UseTreeGroup);
}

pub fn continue_statement(p: &mut Parser) {
    let m = p.marker();

    p.assert(SyntaxKind::ContinueKW);

    p.wrap(m, SyntaxKind::ContinueStatement);
}

pub fn return_statement(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::ReturnKW);

    if p.at_set(set::EXPR) {
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::ReturnStatement)
}

pub fn break_statement(p: &mut Parser) {
    let m = p.marker();
    p.assert(SyntaxKind::BreakKW);

    if p.at_set(set::EXPR) {
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::BreakStatement)
}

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

        // eat tokens until we find an `=` or the end of this statement
        p.recover_until(syntax_set!(Eq, End, LineBreak, RightBrace));
    } else {
        pattern::pattern(p, false, false, &mut HashSet::new());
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

        // Assume that the user meant to initialize the binding.
        code_expression(p);
    }

    p.wrap(m, SyntaxKind::LetBinding)
}

pub fn code(p: &mut Parser, end_set: SyntaxSet) {
    let mut pos = p.current_end();
    while !p.end() && !p.at_set(end_set) {
        if p.eat_if(SyntaxKind::Semicolon) {
            continue;
        }

        trace_fn!("code", "loop pos= {}", pos);
        if p.at_set(MODULE_ITEMS) {
            parse_module_item(p);
            continue;
        }

        statement(p);

        // Verify the expression has clearly ended.
        let last_node = p.last_node();
        let is_self_terminating = last_node.is_some_and(|node| {
            syntax_set!(ForLoop, WhileLoop, CodeBlock, Conditional, MatchExpression)
                .contains(node.kind())
        });

        if !is_self_terminating
            && !p.end()
            && !p.at_set(end_set)
            && !p.eat_if(SyntaxKind::Semicolon)
        {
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
        }

        // If the parser is not progressing, then we have an error
        if pos == p.current_end() && !p.end() {
            // Eat the token and continue trying to parse
            p.unexpected("Expected a statement", None);
        }
        pos = p.current_end();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_utils::*;

    #[test]
    fn test_parse_let_binding() {
        assert_parse_tree!("let x = 1;",
            LetBinding [
                LetKW("let")
                Ident("x")
                Eq("=")
                Int("1")
            ]
            Semicolon(";")
        );
    }

    #[test]
    fn test_parse_let_mut_binding() {
        assert_parse_tree!("let mut x = 1;",
            LetBinding [
                LetKW("let")
                MutKW("mut")
                Ident("x")
                Eq("=")
                Int("1")
            ]
            Semicolon(";")
        );
    }

    #[test]
    fn test_parse_let_binding_uninitialized() {
        assert_parse_tree!("let x;",
            LetBinding [
                LetKW("let")
                Ident("x")
            ]
            Semicolon(";")
        );
    }

    #[test]
    fn test_parse_assignment() {
        assert_parse_tree!("x = 1;",
            Assignment [
                Ident("x")
                Eq("=")
                Int("1")
            ]
            Semicolon(";")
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
                LetBinding [
                    LetKW("let")
                    Ident("x")
                    Eq("=")
                    Int("1")
                ]
                Semicolon(";")
                Assignment [
                    Ident("x")
                    PlusEq("+=")
                    Binary [
                        Ident("x")
                        Star("*")
                        Int("2")
                    ]
                ]
                Semicolon(";")
                LetBinding [
                    LetKW("let")
                    Ident("y")
                    Eq("=")
                    Ident("x")
                ]
                Semicolon(";")
            );
        }
    }

    #[test]
    fn test_parse_statements_unterminated() {
        assert_parse_tree!("let x = 1 x += x * 2 let y = x",
            LetBinding [
                LetKW("let")
                Ident("x")
                Eq("=")
                Int("1")
            ]
            Error(E0006_UNTERMINATED_STATEMENT)
            Assignment [
                Ident("x")
                PlusEq("+=")
                Binary [
                    Ident("x")
                    Star("*")
                    Int("2")
                ]
            ]
            Error(E0006_UNTERMINATED_STATEMENT)
            LetBinding [
                LetKW("let")
                Ident("y")
                Eq("=")
                Ident("x")
            ]
        );
    }

    #[test]
    fn test_parse_let_with_ty() {
        assert_parse_tree!("let x: i32 = 1;",
            LetBinding [
                LetKW("let")
                Ident("x")
                Colon(":")
                Type [
                    Ident("i32")
                ]
                Eq("=")
                Int("1")
            ]
            Semicolon(";")
        );
    }

    #[test]
    fn test_parse_let_with_generic_ty() {
        assert_parse_tree!("let xs: Array<Int> = [];",
            LetBinding [
                LetKW("let")
                Ident("xs")
                Colon(":")
                Type [
                    Ident("Array")
                    TypeArgs [
                        Lt("<")
                        Type [
                            Ident("Int")
                        ]
                        Gt(">")
                    ]
                ]
                Eq("=")
                Array [
                    LeftBracket("[")
                    RightBracket("]")
                ]
            ]
            Semicolon(";")
        );
    }
}
