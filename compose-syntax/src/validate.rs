//! Validation of liberal shapes: well-formed source that the language forbids.
//!
//! The parser accepts a forbidden form when it has one obvious reading, so analysis keeps
//! reading it (ADR 0037). [`validate`] then reports each such form from the tree alone.
//! Its diagnostics are errors, yet they never spoil analysis: they live outside the
//! tree, where analysis does not look for the causes of unknown types.

use crate::{Span, SyntaxKind, SyntaxNode};

/// A liberal shape found where, or with a modifier that, the language forbids.
///
/// Each variant records the spans its rule needs. `compose-library` renders it into a
/// user-facing diagnostic, so wording and fixes change without touching detection.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ValidationDiagnostic {
    /// `pub` on an item declared in a statement list, where nothing outside can see it.
    PublicBlockItem {
        /// The `pub` keyword.
        modifier: Span,
        /// The `pub` keyword and the whitespace after it, which removing `pub` deletes.
        removal: Span,
        /// The item that carries the modifier.
        item: Span,
    },
    /// `pub` on a `let` binding, which no position allows: only module items can be public.
    PublicLet {
        /// The `pub` keyword.
        modifier: Span,
        /// The `pub` keyword and the whitespace after it, which removing `pub` deletes.
        removal: Span,
        /// The binding that carries the modifier.
        binding: Span,
    },
    /// A named argument written `name = value` instead of `name: value`.
    NamedArgumentEquals {
        /// The `=` separator.
        separator: Span,
        /// The `=` and the whitespace before it, which writing `:` replaces.
        replacement: Span,
    },
}

impl ValidationDiagnostic {
    /// The span the diagnostic is reported at.
    pub const fn span(&self) -> Span {
        match self {
            Self::PublicBlockItem { modifier, .. } | Self::PublicLet { modifier, .. } => *modifier,
            Self::NamedArgumentEquals { separator, .. } => *separator,
        }
    }
}

/// Reports every liberal shape in the tree under `root`, in source order.
pub fn validate(root: &SyntaxNode) -> Vec<ValidationDiagnostic> {
    let mut diagnostics = Vec::new();
    visit(root, &mut diagnostics);
    diagnostics
}

/// Checks each child of `node` against the rules for its own form and for the list it
/// sits in, then descends into it, so diagnostics come out in source order.
fn visit(node: &SyntaxNode, diagnostics: &mut Vec<ValidationDiagnostic>) {
    let statement_list = is_statement_list(node.kind());
    for child in node.children() {
        if let Some(diagnostic) = public_let(child) {
            diagnostics.push(diagnostic);
        } else if node.kind() == SyntaxKind::Args
            && let Some(diagnostic) = named_argument_equals(child)
        {
            diagnostics.push(diagnostic);
        } else if statement_list && let Some(diagnostic) = public_block_item(child) {
            diagnostics.push(diagnostic);
        }
        visit(child, diagnostics);
    }
}

/// Reports `pub` on `node` when it is a `let` binding, wherever the binding appears.
fn public_let(node: &SyntaxNode) -> Option<ValidationDiagnostic> {
    if node.kind() != SyntaxKind::LetBinding {
        return None;
    }
    let (modifier, removal) = modifier_removal(node, SyntaxKind::PubKW)?;
    Some(ValidationDiagnostic::PublicLet {
        modifier,
        removal,
        binding: node.span(),
    })
}

/// Whether nodes of `kind` hold a statement list, whose items are block-local.
///
/// A body snippet's root, a block, and a lambda body are statement lists; a module, an
/// implementation, an interface, and a class body are not.
const fn is_statement_list(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::Code | SyntaxKind::CodeBlock | SyntaxKind::Lambda
    )
}

/// Reports `pub` on `entry` when it is a module item in a statement list.
fn public_block_item(entry: &SyntaxNode) -> Option<ValidationDiagnostic> {
    let is_item = matches!(
        entry.kind(),
        SyntaxKind::FnItem
            | SyntaxKind::ClassDecl
            | SyntaxKind::InterfaceDecl
            | SyntaxKind::ExtensionDecl
            | SyntaxKind::ImplBlock
            | SyntaxKind::ModuleDecl
            | SyntaxKind::UseDecl
    );
    if !is_item {
        return None;
    }
    let (modifier, removal) = modifier_removal(entry, SyntaxKind::PubKW)?;
    Some(ValidationDiagnostic::PublicBlockItem {
        modifier,
        removal,
        item: entry.span(),
    })
}

/// Reports `=` as the separator of `argument` when it is a named argument.
///
/// A parameter default also uses `=`, but parameters never sit in an argument list.
fn named_argument_equals(argument: &SyntaxNode) -> Option<ValidationDiagnostic> {
    if argument.kind() != SyntaxKind::Named {
        return None;
    }
    let children = argument.children().as_slice();
    let index = children
        .iter()
        .position(|child| child.kind() == SyntaxKind::Eq)?;
    let separator = children[index].span();
    let replacement = children[..index]
        .iter()
        .rev()
        .take_while(|child| child.kind() == SyntaxKind::WhiteSpace)
        .fold(separator, |span, space| Span::join(space.span(), span));
    Some(ValidationDiagnostic::NamedArgumentEquals {
        separator,
        replacement,
    })
}

/// Finds the direct child of kind `modifier` and the span that deleting it removes: the
/// token and the whitespace that follows it on its line.
fn modifier_removal(node: &SyntaxNode, modifier: SyntaxKind) -> Option<(Span, Span)> {
    let children = node.children().as_slice();
    let index = children.iter().position(|child| child.kind() == modifier)?;
    let token = children[index].span();
    let removal = children[index + 1..]
        .iter()
        .take_while(|child| child.kind() == SyntaxKind::WhiteSpace)
        .fold(token, |span, space| Span::join(span, space.span()));
    Some((token, removal))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_utils::{test_parse, test_parse_module};

    /// Returns the source text each diagnostic is reported at, for readable assertions.
    fn reported(text: &str, root: &SyntaxNode) -> Vec<String> {
        validate(root)
            .iter()
            .map(|diagnostic| {
                let range = diagnostic
                    .span()
                    .range()
                    .expect("a reported span is in the source");
                text[range].to_owned()
            })
            .collect()
    }

    #[test]
    fn public_items_in_statement_lists_are_reported() {
        let text = "pub fn f() {}\nfn g() { pub class C {} }\nlet h = { x => pub fn i() {} x };";
        let root = test_parse(text);
        assert_eq!(reported(text, &root), ["pub", "pub", "pub"]);
        assert!(matches!(
            validate(&root)[1],
            ValidationDiagnostic::PublicBlockItem { .. }
        ));
    }

    #[test]
    fn public_module_members_are_not_reported() {
        let text = "pub fn f() {}\npub class C { pub x: Int }\nimpl C { pub fn m(self) {} }\nmod inner { pub fn g() {} }";
        assert!(validate(&test_parse_module(text)).is_empty());
    }

    #[test]
    fn a_nested_public_item_is_reported_once_in_source_order() {
        let text = "fn outer() { pub fn a() { pub fn b() {} } pub fn c() {} }";
        let root = test_parse_module(text);
        let starts: Vec<_> = validate(&root)
            .iter()
            .map(|diagnostic| diagnostic.span().range().expect("in source").start)
            .collect();
        assert_eq!(starts.len(), 3);
        assert!(starts.is_sorted(), "{starts:?}");
    }

    #[test]
    fn a_public_let_is_a_binding_reported_for_its_modifier() {
        let text = "pub let x = 1;
fn f() { pub let y = 2; y }";
        let root = test_parse(text);
        assert!(root.errors().is_empty(), "{:?}", root.errors());
        let bindings: Vec<_> = root
            .children()
            .filter(|node| node.kind() == SyntaxKind::LetBinding)
            .collect();
        assert_eq!(bindings.len(), 1);
        let diagnostics = validate(&root);
        assert_eq!(diagnostics.len(), 2);
        assert!(
            diagnostics
                .iter()
                .all(|diagnostic| matches!(diagnostic, ValidationDiagnostic::PublicLet { .. }))
        );
    }

    #[test]
    fn a_public_let_at_module_level_stays_a_syntax_error() {
        let root = test_parse_module("pub let x = 1;");
        assert!(!root.errors().is_empty());
    }

    #[test]
    fn a_named_argument_written_with_equals_is_named() {
        let text = "f(1, b = 2, c: 3)";
        let root = test_parse(text);
        assert!(root.errors().is_empty(), "{:?}", root.errors());
        let diagnostics = validate(&root);
        let [ValidationDiagnostic::NamedArgumentEquals { replacement, .. }] = diagnostics[..]
        else {
            panic!("expected one named argument with `=`: {diagnostics:?}");
        };
        assert_eq!(&text[replacement.range().expect("in source")], " =");
    }

    #[test]
    fn other_assignments_in_arguments_stay_syntax_errors() {
        for text in ["f(x.y = 1)", "f((a = 1))"] {
            let root = test_parse(text);
            assert!(!root.errors().is_empty(), "{text}");
            assert!(validate(&root).is_empty(), "{text}");
        }
    }

    #[test]
    fn a_parameter_default_is_not_a_named_argument() {
        let root = test_parse_module("fn f(a: Int = 1) {}");
        assert!(validate(&root).is_empty());
    }

    #[test]
    fn removing_the_modifier_takes_the_space_after_it() {
        let text = "pub  fn f() {}";
        let root = test_parse(text);
        let [ValidationDiagnostic::PublicBlockItem { removal, item, .. }] = validate(&root)[..]
        else {
            panic!("expected one public block item");
        };
        assert_eq!(&text[removal.range().expect("in source")], "pub  ");
        assert_eq!(&text[item.range().expect("in source")], text);
    }
}
