//! Owned source text paired with its stable file identity and parsed tree.

use crate::ast::ModuleContents;
use crate::file::{FileId, FileTable, Lease};
use crate::node::LinkedNode;
use crate::{Span, SyntaxError, SyntaxNode, parse};
use std::iter;
use std::sync::Arc;

/// Immutable parsed Compose module source.
///
/// Uses reference counting, so it is quite inexpensive to clone
#[derive(Clone, Debug)]
pub struct Source(Arc<Repr>);

#[derive(Debug)]
struct Repr {
    id: FileId,
    /// Keeps the identity's path resolvable while this source lives.
    _lease: Lease,
    text: String,
    root_node: SyntaxNode,
    /// The byte indexes of the start of each line
    line_starts: Vec<usize>,
}

impl Source {
    /// Parses a standalone source under a synthetic display `name`.
    ///
    /// The source has a distinct identity, released when its last clone drops.
    /// Sources that refer to each other, such as a program's modules, take their
    /// identities from one shared [`FileTable`] instead.
    pub fn from_string(name: &str, text: impl Into<String>) -> Self {
        // The table lives until the source has taken its own lease.
        let mut files = FileTable::new();
        let id = files.fresh(name);
        Self::new(id, text.into())
    }

    /// Parses module source with a live identity from a [`FileTable`].
    ///
    /// The source keeps the identity live for as long as any clone exists, even
    /// after the table is dropped.
    pub fn new(file_id: FileId, text: String) -> Self {
        let lease = Lease::new(file_id);
        let line_starts = line_starts(&text, 0).collect();
        let root_node = parse(&text, file_id);
        Self(Arc::new(Repr {
            line_starts,
            id: file_id,
            _lease: lease,
            text,
            root_node,
        }))
    }

    /// Returns this snapshot's file identity.
    pub fn id(&self) -> FileId {
        self.0.id
    }

    /// Returns the authored source text.
    pub fn text(&self) -> &str {
        &self.0.text
    }

    /// Returns text covered by a same-file, UTF-8-aligned span.
    pub fn span_text(&self, span: Span) -> Option<&str> {
        if self.0.id != span.id()? {
            return None;
        }

        self.0.text.get(span.range()?)
    }

    /// Returns the typed module-root view.
    pub fn module(&self) -> ModuleContents<'_> {
        self.0
            .root_node
            .cast()
            .expect("parsed source file should finish into a module contents")
    }

    /// Returns the lossless syntax-tree root.
    pub fn root_node(&self) -> &SyntaxNode {
        &self.0.root_node
    }

    /// Returns byte offsets at which source lines begin.
    pub fn line_starts(&self) -> &[usize] {
        &self.0.line_starts
    }

    /// Append module source and reparse the complete file, preserving its root kind.
    pub fn append(&mut self, text: &str) {
        let new_text = format!("{}{}", self.0.text, text);
        *self = Self::new(self.id(), new_text);
    }

    /// Returns non-fatal syntax diagnostics in this snapshot.
    pub fn warnings(&self) -> Vec<SyntaxError> {
        self.0.root_node.warnings()
    }

    /// Finds the node whose stored span exactly equals `span`.
    pub fn find(&self, span: Span) -> Option<LinkedNode<'_>> {
        LinkedNode::new(&self.0.root_node).find(span)
    }
}

/// Iterates byte offsets at which lines begin, adding `offset` after line one.
pub fn line_starts(source: &str, offset: usize) -> impl '_ + Iterator<Item = usize> {
    iter::once(0).chain(source.match_indices('\n').map(move |(i, _)| i + 1 + offset))
}

impl AsRef<str> for Source {
    fn as_ref(&self) -> &str {
        self.text()
    }
}
