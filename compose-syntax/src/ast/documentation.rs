//! Extraction of authored documentation attached to declarations.

use ecow::EcoString;

use crate::{
    SyntaxNode,
    ast::{AstNode, macros::node},
};

node! {
    struct DocComment
}

impl<'a> DocComment<'a> {
    fn text(self) -> &'a str {
        let t = &self.0.text();
        let t = t.strip_prefix("///").unwrap_or(t);
        t.strip_prefix(' ').unwrap_or(t)
    }
}

/// Extracts the leading `///` comments attached to a declaration node.
pub(crate) fn documentation(node: &SyntaxNode) -> Option<EcoString> {
    let lines: Vec<_> = node
        .children()
        .take_while(|child| child.kind().is_trivia())
        .filter_map(|c| DocComment::from_untyped(c).map(DocComment::text))
        .collect();

    (!lines.is_empty()).then(|| lines.join("\n").into())
}
