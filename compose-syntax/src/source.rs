use crate::ast::ModuleContents;
use crate::file::FileId;
use crate::node::LinkedNode;
use crate::{Span, SyntaxError, SyntaxNode, parse};
use std::iter;
use std::path::PathBuf;
use std::sync::Arc;

/// A Compose source file.
///
/// Uses reference counting, so it is quite inexpensive to clone
#[derive(Clone, Debug)]
pub struct Source(Arc<Repr>);

#[derive(Clone, Debug)]
struct Repr {
    id: FileId,
    text: String,
    root_node: SyntaxNode,
    /// The byte indexes of the start of each line
    line_starts: Vec<usize>,
}

impl Source {
    pub fn from_file(path: impl Into<PathBuf>, text: String) -> Self {
        Self::new(FileId::new(path), text)
    }

    pub fn from_string(name: &str, text: impl Into<String>) -> Self {
        Self::new(FileId::fake(name), text.into())
    }

    pub fn new(file_id: FileId, text: String) -> Self {
        let line_starts = line_starts(&text, 0).collect();
        let root_node = parse(&text, file_id);
        Self(Arc::new(Repr {
            line_starts,
            id: file_id,
            text,
            root_node,
        }))
    }

    pub fn id(&self) -> FileId {
        self.0.id
    }

    pub fn text(&self) -> &str {
        &self.0.text
    }

    pub fn span_text(&self, span: Span) -> Option<&str> {
        if self.0.id != span.id()? {
            return None;
        }

        self.0.text.get(span.range()?)
    }

    pub fn module(&self) -> ModuleContents<'_> {
        self.0
            .root_node
            .cast()
            .expect("parsed source file should finish into a module contents")
    }

    pub fn root_node(&self) -> &SyntaxNode {
        &self.0.root_node
    }

    pub fn line_starts(&self) -> &[usize] {
        &self.0.line_starts
    }

    /// Append module source and reparse the complete file, preserving its root kind.
    pub fn append(&mut self, text: &str) {
        let new_text = format!("{}{}", self.0.text, text);
        *self = Self::new(self.id(), new_text);
    }

    pub fn warnings(&self) -> Vec<SyntaxError> {
        self.0.root_node.warnings()
    }

    pub fn find(&self, span: Span) -> Option<LinkedNode<'_>> {
        LinkedNode::new(&self.0.root_node).find(span)
    }
}

pub fn line_starts(source: &str, offset: usize) -> impl '_ + Iterator<Item = usize> {
    iter::once(0).chain(source.match_indices('\n').map(move |(i, _)| i + 1 + offset))
}

impl AsRef<str> for Source {
    fn as_ref(&self) -> &str {
        self.text()
    }
}
