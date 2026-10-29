//! Static item lists, nested modules, and `use` trees.
//!
//! This module owns declarations that introduce entries in a module namespace.
//! Function bodies may contain nested items, so the statement-list parser calls
//! [`item`] when it encounters an item starter; executable statements remain in
//! `statements`.

use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::parser::classes::class_decl;
use crate::parser::extensions::extension_decl;
use crate::parser::funcs::{fn_item, interface_decl};
use crate::parser::implementations::impl_block;
use crate::set::{MODULE_ITEMS, SyntaxSet, syntax_set};

/// Parses static items until `end_set` without consuming the terminating token.
///
/// Empty semicolons are accepted between items. Any other non-item token is
/// retained as an error node so callers can continue using the lossless tree.
pub(super) fn module_contents(p: &mut Parser, end_set: SyntaxSet) {
    while !p.end() && !p.at_set(end_set) {
        if p.eat_if(SyntaxKind::Semicolon) {
            continue;
        }

        item(p);
    }
}

/// Parses one static declaration at the parser's current position.
///
/// The current token, or the token after `pub`, must start an item. On invalid
/// input this function emits a recoverable error and advances the parser.
pub(super) fn item(p: &mut Parser) {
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
        SyntaxKind::ExtensionKW => extension_decl(p),
        SyntaxKind::ImplKW => impl_block(p),
        _ => {
            p.unexpected("expected a module item", Some(MODULE_ITEMS));
        }
    }
}

/// Parses an inline or external module declaration.
///
/// Inline contents use the same static-item grammar as the containing module.
/// External declarations end at their semicolon; locating the referenced file
/// is deliberately left to project loading and resolution.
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

/// Parses a `use` declaration and its path/group tree.
fn use_decl(p: &mut Parser) {
    let m = p.before_doc_comments();
    p.eat_if(SyntaxKind::PubKW);
    p.assert(SyntaxKind::UseKW);
    use_tree(p, 0);
    p.expect(SyntaxKind::Semicolon);
    p.wrap(m, SyntaxKind::UseDecl);
}

/// Parses one import-tree path, leaf, or group.
///
/// Nesting is capped to keep adversarial source from overflowing the parser
/// stack. Reaching the cap records an error and preserves the remaining tokens.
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

/// Skips a malformed import while leaving separators and delimiters to their
/// owning parser. Item starters protect declarations after an unfinished group.
fn recover_import(p: &mut Parser<'_>) {
    while !import_group_end(p) && !p.at(SyntaxKind::Comma) {
        p.eat();
    }
}

/// Returns whether the current token belongs to the import's caller.
fn import_group_end(p: &Parser<'_>) -> bool {
    p.current().is_terminator()
        || matches!(
            p.current(),
            SyntaxKind::FnKW
                | SyntaxKind::ClassKW
                | SyntaxKind::ExtensionKW
                | SyntaxKind::ImplKW
                | SyntaxKind::InterfaceKW
                | SyntaxKind::ModKW
                | SyntaxKind::UseKW
                | SyntaxKind::PubKW
                | SyntaxKind::LetKW
        )
}

/// Parses a grouped import at the supplied tree depth, including its braces.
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

#[cfg(test)]
mod tests {
    #[test]
    fn parses_generic_extension_declarations() {
        let source = crate::Source::from_string(
            "extension.cmps",
            "extension<T> VecFallback for Vec<T> { fn fallback(self, value: T) -> T { value } }",
        );

        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );

        let legacy = crate::Source::from_string(
            "legacy-extension.cmps",
            "extension VecFallback<T> for Vec<T> { fn fallback(self, value: T) -> T { value } }",
        );
        assert!(!legacy.root_node().errors().is_empty());
    }
}
