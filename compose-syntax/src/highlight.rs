//! Syntax highlighting classification shared by every Compose tool.
//!
//! The language server's semantic tokens and the `compose highlight` command
//! both color source with [`highlight`], so an editor and a rendered page agree
//! on what each token is. Classification reads only the syntax tree. It does not
//! resolve names, so where syntax alone cannot tell a type from a module, such as
//! the leading segments of a path, it falls back to the naming convention that
//! types start with an uppercase letter.

use crate::{Lexer, LinkedNode, SyntaxKind, SyntaxNode};
use std::ops::Range;

/// What a highlighted token is, from a reader's point of view.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Tag {
    /// A reserved word, including `self` and the boolean literals.
    Keyword,
    /// A comment that is not documentation.
    Comment,
    /// A documentation comment.
    DocComment,
    /// A string literal.
    String,
    /// An integer or float literal.
    Number,
    /// An operator such as `+`, `==`, or `->`.
    Operator,
    /// A module or import path segment.
    Namespace,
    /// A class name.
    Class,
    /// An interface name.
    Interface,
    /// Any other type name, including associated types.
    Type,
    /// A generic type parameter.
    TypeParameter,
    /// A free function.
    Function,
    /// A function declared inside a type, interface, or extension, or called
    /// through a receiver.
    Method,
    /// A function or closure parameter, or a named argument.
    Parameter,
    /// A local binding or any other value name.
    Variable,
    /// A class field.
    Property,
}

impl Tag {
    /// Every tag, in a fixed order hosts may use as a legend.
    pub const ALL: [Tag; 16] = [
        Tag::Keyword,
        Tag::Comment,
        Tag::DocComment,
        Tag::String,
        Tag::Number,
        Tag::Operator,
        Tag::Namespace,
        Tag::Class,
        Tag::Interface,
        Tag::Type,
        Tag::TypeParameter,
        Tag::Function,
        Tag::Method,
        Tag::Parameter,
        Tag::Variable,
        Tag::Property,
    ];

    /// Returns a stable lowercase name, suitable for CSS classes.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Tag::Keyword => "keyword",
            Tag::Comment => "comment",
            Tag::DocComment => "doc-comment",
            Tag::String => "string",
            Tag::Number => "number",
            Tag::Operator => "operator",
            Tag::Namespace => "namespace",
            Tag::Class => "class",
            Tag::Interface => "interface",
            Tag::Type => "type",
            Tag::TypeParameter => "type-parameter",
            Tag::Function => "function",
            Tag::Method => "method",
            Tag::Parameter => "parameter",
            Tag::Variable => "variable",
            Tag::Property => "property",
        }
    }
}

/// One classified token.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Highlight {
    /// Byte range of the token in the source text.
    pub range: Range<usize>,
    /// What the token is.
    pub tag: Tag,
    /// Whether the token introduces the name rather than refers to it.
    pub declaration: bool,
}

/// Classifies the tokens of a parsed tree, in source order.
///
/// Whitespace and punctuation such as brackets, commas, and semicolons are not
/// reported. Tokens the parser could not place are still classified by what
/// the lexer sees, so keywords stay colored while code is being typed.
#[must_use]
pub fn highlight(root: &SyntaxNode) -> Vec<Highlight> {
    let mut highlights = Vec::new();
    visit(&LinkedNode::new(root), &mut highlights);
    highlights
}

/// Classifies `node` and its descendants into `out`.
fn visit(node: &LinkedNode<'_>, out: &mut Vec<Highlight>) {
    let syntax = node.node();
    if syntax.kind() == SyntaxKind::Error && syntax.children().len() == 0 {
        relex(syntax, node.range().start, out);
        return;
    }
    if syntax.children().len() == 0 {
        if let Some((tag, declaration)) = classify(node) {
            out.push(Highlight {
                range: node.range(),
                tag,
                declaration,
            });
        }
        return;
    }
    for child in node.children() {
        visit(&child, out);
    }
}

/// Classifies the text of an unplaced error leaf token by token.
fn relex(error: &SyntaxNode, start: usize, out: &mut Vec<Highlight>) {
    let Some(file) = error.errors().first().and_then(|error| error.span.id()) else {
        return;
    };
    let text = error.text();
    let mut lexer = Lexer::new(text, file);
    let mut from = 0;
    loop {
        let (kind, _) = lexer.next();
        let to = lexer.cursor();
        if kind == SyntaxKind::End || to == from {
            break;
        }
        if let Some(tag) = token_tag(kind, &text[from..to]) {
            out.push(Highlight {
                range: start + from..start + to,
                tag,
                declaration: false,
            });
        }
        from = to;
    }
}

/// Classifies a leaf token from its own kind and its place in the tree.
fn classify(leaf: &LinkedNode<'_>) -> Option<(Tag, bool)> {
    let syntax = leaf.node();
    if syntax.kind() != SyntaxKind::Ident {
        return token_tag(syntax.kind(), syntax.text()).map(|tag| (tag, false));
    }
    if syntax.text() == "self" {
        return Some((Tag::Keyword, false));
    }
    let Some(parent) = leaf.parent() else {
        return Some((Tag::Variable, false));
    };
    Some(identifier(leaf, parent))
}

/// Classifies tokens whose meaning does not depend on context.
fn token_tag(kind: SyntaxKind, text: &str) -> Option<Tag> {
    Some(match kind {
        SyntaxKind::Comment => Tag::Comment,
        SyntaxKind::DocComment => Tag::DocComment,
        SyntaxKind::Str => Tag::String,
        SyntaxKind::Int | SyntaxKind::Float => Tag::Number,
        SyntaxKind::Bool => Tag::Keyword,
        SyntaxKind::Ident if text == "self" => Tag::Keyword,
        SyntaxKind::Ident => Tag::Variable,
        kind => match kind.fixed_text() {
            Some(word) if word.starts_with(|c: char| c.is_ascii_alphabetic()) => Tag::Keyword,
            Some(_) if is_operator(kind) => Tag::Operator,
            _ => return None,
        },
    })
}

/// Reports whether a fixed token is an operator rather than punctuation.
fn is_operator(kind: SyntaxKind) -> bool {
    !matches!(
        kind,
        SyntaxKind::LeftBrace
            | SyntaxKind::RightBrace
            | SyntaxKind::LeftBracket
            | SyntaxKind::RightBracket
            | SyntaxKind::LeftParen
            | SyntaxKind::RightParen
            | SyntaxKind::Comma
            | SyntaxKind::Semicolon
            | SyntaxKind::Colon
            | SyntaxKind::ColonColon
            | SyntaxKind::Dot
            | SyntaxKind::Underscore
    )
}

/// Classifies an identifier by the production that contains it.
fn identifier(leaf: &LinkedNode<'_>, parent: &LinkedNode<'_>) -> (Tag, bool) {
    let declaration = |tag| (tag, true);
    let reference = |tag| (tag, false);
    match parent.node().kind() {
        SyntaxKind::FnItem if inside_type(parent) => declaration(Tag::Method),
        SyntaxKind::FnItem => declaration(Tag::Function),
        SyntaxKind::ClassDecl => declaration(Tag::Class),
        SyntaxKind::InterfaceDecl => declaration(Tag::Interface),
        SyntaxKind::ExtensionDecl => reference(Tag::Type),
        SyntaxKind::ModuleDecl => declaration(Tag::Namespace),
        SyntaxKind::TypeParam => declaration(Tag::TypeParameter),
        SyntaxKind::AssociatedTypeDecl | SyntaxKind::AssociatedType => declaration(Tag::Type),
        SyntaxKind::ClassField => declaration(Tag::Property),
        SyntaxKind::ClassLiteralField => reference(Tag::Property),
        SyntaxKind::ClassLiteral => reference(Tag::Class),
        SyntaxKind::Param => declaration(Tag::Parameter),
        SyntaxKind::Named => reference(Tag::Parameter),
        SyntaxKind::LetBinding
        | SyntaxKind::Destructuring
        | SyntaxKind::TypedPattern
        | SyntaxKind::ForLoop => declaration(Tag::Variable),
        SyntaxKind::ModuleImport | SyntaxKind::ImportItem => reference(Tag::Namespace),
        SyntaxKind::UseTreePath => reference(Tag::Namespace),
        SyntaxKind::UseTreeLeaf => reference(by_case(leaf, Tag::Variable)),
        SyntaxKind::NamedType
        | SyntaxKind::QualifiedType
        | SyntaxKind::ProjectionType
        | SyntaxKind::AssociatedTypeBinding
        | SyntaxKind::Bound
        | SyntaxKind::BoundRequirement => reference(if followed_by_path(leaf) {
            Tag::Namespace
        } else {
            Tag::Type
        }),
        SyntaxKind::FieldAccess if is_first(leaf) => reference(Tag::Variable),
        SyntaxKind::FieldAccess if is_callee(parent) => reference(Tag::Method),
        SyntaxKind::FieldAccess => reference(Tag::Property),
        SyntaxKind::PathAccess if followed_by_path(leaf) => {
            reference(by_case(leaf, Tag::Namespace))
        }
        SyntaxKind::PathAccess if is_callee(parent) => reference(Tag::Function),
        SyntaxKind::PathAccess => reference(Tag::Variable),
        SyntaxKind::FuncCall if is_first(leaf) => reference(Tag::Function),
        _ => reference(Tag::Variable),
    }
}

/// Reports whether a function item is declared inside a type-like body.
fn inside_type(function: &LinkedNode<'_>) -> bool {
    function.parent().is_some_and(|parent| {
        matches!(
            parent.node().kind(),
            SyntaxKind::ImplBlock
                | SyntaxKind::InterfaceDecl
                | SyntaxKind::ExtensionDecl
                | SyntaxKind::ClassDecl
        )
    })
}

/// Reports whether `node` is the callee of the call that contains it.
fn is_callee(node: &LinkedNode<'_>) -> bool {
    node.parent()
        .is_some_and(|parent| parent.node().kind() == SyntaxKind::FuncCall && is_first(node))
}

/// Reports whether `node` is its parent's first non-trivia child.
fn is_first(node: &LinkedNode<'_>) -> bool {
    node.parent().is_some_and(|parent| {
        parent
            .children()
            .find(|child| !child.node().kind().is_trivia())
            .is_some_and(|first| first.range() == node.range())
    })
}

/// Reports whether `::` follows `node` among its siblings.
fn followed_by_path(node: &LinkedNode<'_>) -> bool {
    node.parent().is_some_and(|parent| {
        parent
            .children()
            .skip_while(|child| child.range() != node.range())
            .skip(1)
            .find(|child| !child.node().kind().is_trivia())
            .is_some_and(|next| next.node().kind() == SyntaxKind::ColonColon)
    })
}

/// Picks [`Tag::Type`] for a capitalized name and `otherwise` for the rest.
///
/// Syntax cannot tell a type from a module or a value in an import or a path,
/// so the naming convention decides.
fn by_case(leaf: &LinkedNode<'_>, otherwise: Tag) -> Tag {
    if leaf.node().text().starts_with(char::is_uppercase) {
        Tag::Type
    } else {
        otherwise
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Source;

    /// Returns each highlighted token's text and tag name, marking declarations.
    fn tags(text: &str) -> Vec<(String, String)> {
        let source = Source::from_string("highlight.cmps", text);
        highlight(source.root_node())
            .into_iter()
            .map(|highlight| {
                let name = highlight.tag.name();
                let name = if highlight.declaration {
                    format!("{name}*")
                } else {
                    name.to_string()
                };
                (text[highlight.range].to_string(), name)
            })
            .collect()
    }

    fn has(tags: &[(String, String)], text: &str, tag: &str) -> bool {
        tags.iter().any(|(t, n)| t == text && n == tag)
    }

    #[test]
    fn declarations_and_references() {
        let tags = tags(
            "/// Docs\npub class Point<T> { x: T }\n\
             interface Shape { fn area(self) -> float; }\n\
             fn main(a: int) -> int {\n    // note\n    let p = Point { x: 1 };\n    \
             p.area(); io::print(\"hi\", true); Color::Red; a + 2.5\n}",
        );
        for (text, tag) in [
            ("/// Docs", "doc-comment"),
            ("pub", "keyword"),
            ("class", "keyword"),
            ("Point", "class*"),
            ("T", "type-parameter*"),
            ("x", "property*"),
            ("T", "type"),
            ("Shape", "interface*"),
            ("area", "method*"),
            ("self", "keyword"),
            ("float", "type"),
            ("main", "function*"),
            ("a", "parameter*"),
            ("->", "operator"),
            ("// note", "comment"),
            ("p", "variable*"),
            ("Point", "class"),
            ("x", "property"),
            ("1", "number"),
            ("p", "variable"),
            ("area", "method"),
            ("io", "namespace"),
            ("print", "function"),
            ("\"hi\"", "string"),
            ("true", "keyword"),
            ("Color", "type"),
            ("Red", "variable"),
            ("+", "operator"),
            ("2.5", "number"),
        ] {
            assert!(has(&tags, text, tag), "{text} as {tag} in {tags:?}");
        }
        assert!(!tags.iter().any(|(t, _)| t == "{" || t == ";" || t == ","));
    }

    #[test]
    fn unplaced_tokens_keep_their_lexical_class() {
        let tags = tags("enum Color { Red }");
        assert!(has(&tags, "enum", "keyword"), "{tags:?}");
        assert!(tags.iter().all(|(t, _)| !t.trim().is_empty()));
    }

    #[test]
    fn highlights_are_ordered_and_disjoint() {
        let text = "fn f(x: int) { let y = x * 2; if (y > 1) { return y; } }";
        let source = Source::from_string("order.cmps", text);
        let highlights = highlight(source.root_node());
        for pair in highlights.windows(2) {
            assert!(pair[0].range.end <= pair[1].range.start, "{pair:?}");
        }
    }
}
