//! Executable code-list views and their result-expression contract.

use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::{ClassDecl, ExtensionDecl, FnItem, ImplBlock, InterfaceDecl, Statement};

node! {
    struct Code
}

impl<'a> Code<'a> {
    pub fn imports(self) -> impl DoubleEndedIterator<Item = crate::ast::UseDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
    pub fn functions(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn classes(self) -> impl DoubleEndedIterator<Item = ClassDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn interfaces(self) -> impl DoubleEndedIterator<Item = InterfaceDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn implementations(self) -> impl DoubleEndedIterator<Item = ImplBlock<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn extensions(self) -> impl DoubleEndedIterator<Item = ExtensionDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn statements(self) -> impl DoubleEndedIterator<Item = Statement<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

/// A source statement together with its explicit value-discard marker.
#[derive(Debug, Clone, Copy)]
pub struct CodeStatement<'a> {
    /// The executable statement, excluding intervening function items.
    pub statement: Statement<'a>,
    /// A semicolon following this statement discards its normal value.
    pub discarded: bool,
}

/// Read statements in source order, retaining semicolons from the syntax tree.
pub fn code_statements(node: &SyntaxNode) -> Vec<CodeStatement<'_>> {
    let mut statements: Vec<CodeStatement<'_>> = Vec::new();
    for child in node.children() {
        if let Some(statement) = child.cast::<Statement<'_>>() {
            statements.push(CodeStatement {
                statement,
                discarded: false,
            });
        } else if child.kind() == crate::SyntaxKind::Semicolon
            && let Some(last) = statements.last_mut()
        {
            last.discarded = true;
        }
    }
    statements
}

/// Whether this body's own syntax is malformed. Nested item errors belong to
/// their independent declarations/bodies and do not invalidate the outer body.
pub fn body_is_malformed(node: &SyntaxNode) -> bool {
    if node.cast::<FnItem<'_>>().is_some() {
        return false;
    }
    if node.kind() == crate::SyntaxKind::Error {
        return !node.errors().is_empty();
    }
    node.children().any(body_is_malformed)
}
