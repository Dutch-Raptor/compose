//! Dense identities assigned to syntax expressions for downstream table joins.
//!
//! Build one [`ExprIdTable`] per analysis snapshot and visit every participating
//! source before resolution. Resolver, checker, evaluator, and editor tables can
//! then join facts through [`ExprId`] without retaining AST wrappers.

use compose_syntax::{Span, SyntaxNode};
use compose_utils::id::IdAllocator;
use indexmap::IndexMap;
use std::num::NonZeroU64;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
/// Stable identity assigned to a syntax node within one analysis snapshot.
pub struct ExprId(NonZeroU64);

impl ExprId {
    /// Creates a new instance of the struct using the provided `id`.
    ///
    /// # Parameters
    /// - `id`: A `u64` value to initialise the struct. Must be a non-zero value.
    ///
    /// # Returns
    /// Returns a new instance of the struct if the provided `id` is valid.
    ///
    /// # Panics
    /// This function will panic if `id` is zero, as it attempts to create a
    /// `NonZeroU64` which requires a non-zero input.
    pub fn new(id: u64) -> Self {
        Self(NonZeroU64::new(id).expect("ExprId must be non-zero"))
    }

    /// Returns the numerically following identity, saturating at `u64::MAX`.
    pub fn next(&self) -> Self {
        Self(self.0.saturating_add(1))
    }
}

impl From<NonZeroU64> for ExprId {
    fn from(id: NonZeroU64) -> Self {
        Self(id)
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
    pub fn new() -> Self {
        Self {
            span_to_expr_id: IndexMap::new(),
            expr_id_to_span: IndexMap::new(),
            id_allocator: IdAllocator::new(),
        }
    }

    /// Returns the existing identity for `span` or allocates one.
    pub fn get_or_insert(&mut self, span: Span) -> ExprId {
        self.span_to_expr_id
            .entry(span)
            .or_insert_with(|| {
                let expr_id = self.id_allocator.allocate();
                self.expr_id_to_span.insert(expr_id, span);
                expr_id
            })
            .clone()
    }

    /// Returns the syntax span assigned to `expr_id`.
    pub fn get_span(&self, expr_id: ExprId) -> Option<Span> {
        self.expr_id_to_span.get(&expr_id).copied()
    }

    /// Returns the identity previously assigned to `span`.
    pub fn get_expr_id(&self, span: Span) -> Option<ExprId> {
        self.span_to_expr_id.get(&span).copied()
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
