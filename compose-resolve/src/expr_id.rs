//! Dense identities assigned to syntax expressions for downstream table joins.
//!
//! Build one [`ExprIdTable`] per analysis snapshot and visit every participating
//! source before resolution. Resolver, checker, evaluator, and editor tables can
//! then join facts through [`ExprId`] without retaining AST wrappers.

use compose_syntax::{Span, SyntaxNode};
use compose_utils::id::IdAllocator;
use indexmap::IndexMap;
use std::num::NonZeroU64;

compose_utils::define_id! {
    /// Stable identity assigned to a syntax node within one analysis snapshot.
    pub struct ExprId;
}

impl ExprId {
    /// Creates an expression identity from its stored representation.
    ///
    /// # Panics
    /// Panics if `id` is zero.
    #[must_use]
    pub const fn new(id: u64) -> Self {
        Self(NonZeroU64::new(id).expect("ExprId must be non-zero"))
    }
}

/// Bidirectional mapping between syntax spans and expression identities.
///
/// One table belongs to one immutable source snapshot. Reusing it after source
/// changes would associate semantic results with stale syntax.
#[derive(Debug)]
pub struct ExprIdTable {
    span_to_expr_id: IndexMap<Span, ExprId>,
    expr_id_to_span: IndexMap<ExprId, Span>,
    id_allocator: IdAllocator<ExprId>,
}

impl ExprIdTable {
    /// Creates an empty expression-identity table.
    #[must_use]
    pub fn new() -> Self {
        Self {
            span_to_expr_id: IndexMap::new(),
            expr_id_to_span: IndexMap::new(),
            id_allocator: IdAllocator::new(),
        }
    }

    /// Returns the existing identity for `span` or allocates one.
    pub fn get_or_insert(&mut self, span: Span) -> ExprId {
        *self.span_to_expr_id.entry(span).or_insert_with(|| {
            let expr_id = self.id_allocator.allocate();
            self.expr_id_to_span.insert(expr_id, span);
            expr_id
        })
    }

    /// Returns the syntax span assigned to `expr_id`.
    #[must_use]
    pub fn get_span(&self, expr_id: ExprId) -> Option<Span> {
        self.expr_id_to_span.get(&expr_id).copied()
    }

    /// Returns the identity previously assigned to `span`.
    #[must_use]
    pub fn get_expr_id(&self, span: Span) -> Option<ExprId> {
        self.span_to_expr_id.get(&span).copied()
    }
}

impl Default for ExprIdTable {
    fn default() -> Self {
        Self::new()
    }
}

impl ExprIdTable {
    /// Assigns identities to `node` and all descendants in preorder.
    pub fn visit_node(&mut self, node: &SyntaxNode) {
        self.get_or_insert(node.span());
        for child in node.children() {
            self.visit_node(child);
        }
    }
}
