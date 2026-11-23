//! Binding, destructuring, and match-pattern views.

use crate::ast::macros::node;
use crate::ast::{
    AstNode, ErrorNode, Expr, Ident, Named, Underscore, Unit, after, expr_in, pattern_in,
};
use crate::{Span, SyntaxKind, SyntaxNode};

#[derive(Debug, Clone, Copy)]
pub enum Pattern<'a> {
    Single(Expr<'a>),
    PlaceHolder(Underscore<'a>),
    Destructuring(Destructuring<'a>),
    LiteralPattern(LiteralPattern<'a>),
    TypedPattern(TypedPattern<'a>),
    /// A required pattern that is missing or could not be parsed.
    ///
    /// Only slot accessors produce it; casting an error node to `Pattern` yields `None`.
    Error(ErrorNode<'a>),
}

impl<'a> Pattern<'a> {
    pub fn bindings(self) -> Vec<Ident<'a>> {
        match self {
            Pattern::Single(Expr::Ident(i)) => vec![i],
            Pattern::Destructuring(v) => v.bindings(),
            Pattern::TypedPattern(typed) => typed.pattern().bindings(),
            Pattern::PlaceHolder(_) => vec![],
            Pattern::LiteralPattern(_) => vec![],
            Pattern::Single(_) => vec![],
            Pattern::Error(_) => vec![],
        }
    }
}

impl<'a> AstNode<'a> for Pattern<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::Underscore => Some(Self::PlaceHolder(Underscore::from_untyped(node)?)),
            SyntaxKind::Destructuring => {
                Some(Self::Destructuring(Destructuring::from_untyped(node)?))
            }
            SyntaxKind::TypedPattern => Some(Self::TypedPattern(TypedPattern::from_untyped(node)?)),
            _ => match LiteralPattern::from_untyped(node) {
                Some(lit) => Some(Self::LiteralPattern(lit)),
                None => node.cast().map(Self::Single),
            },
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Self::Single(e) => e.to_untyped(),
            Self::PlaceHolder(u) => u.to_untyped(),
            Self::Destructuring(d) => d.to_untyped(),
            Self::LiteralPattern(lit) => lit.to_untyped(),
            Self::TypedPattern(typed_binding) => typed_binding.to_untyped(),
            Self::Error(error) => error.to_untyped(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum LiteralPattern<'a> {
    Int(Expr<'a>),
    Float(Expr<'a>),
    Str(Expr<'a>),
    Bool(Expr<'a>),
    Unit(Unit<'a>),
}

impl<'a> AstNode<'a> for LiteralPattern<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::Int => Some(Self::Int(Expr::from_untyped(node)?)),
            SyntaxKind::Float => Some(Self::Float(Expr::from_untyped(node)?)),
            SyntaxKind::Str => Some(Self::Str(Expr::from_untyped(node)?)),
            SyntaxKind::Bool => Some(Self::Bool(Expr::from_untyped(node)?)),
            SyntaxKind::Unit => Some(Self::Unit(Unit::from_untyped(node)?)),
            _ => None,
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Self::Int(i) => i.to_untyped(),
            Self::Float(f) => f.to_untyped(),
            Self::Str(s) => s.to_untyped(),
            Self::Bool(b) => b.to_untyped(),
            Self::Unit(u) => u.to_untyped(),
        }
    }
}

node! {
    struct Destructuring
}

node! {
    struct Spread
}

impl<'a> Destructuring<'a> {
    pub fn items(self) -> impl DoubleEndedIterator<Item = DestructuringItem<'a>> {
        self.0.cast_children()
    }

    pub fn bindings(self) -> Vec<Ident<'a>> {
        self.items()
            .flat_map(|binding| match binding {
                DestructuringItem::Named(named) => named.pattern().bindings(),
                DestructuringItem::Pattern(pattern) => pattern.bindings(),
                DestructuringItem::Spread(spread) => spread.sink_ident().into_iter().collect(),
            })
            .collect()
    }
}

node! {
    struct TypedPattern
}

impl<'a> TypedPattern<'a> {
    pub fn ty(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// The pattern after the type name.
    pub fn pattern(self) -> Pattern<'a> {
        let children = self.0.children().as_slice();
        let ty = children
            .iter()
            .position(|node| node.kind() == SyntaxKind::Ident);
        pattern_in(self.0, ty.map_or(&[], |at| &children[at + 1..]))
    }
}

pub enum DestructuringItem<'a> {
    Pattern(Pattern<'a>),
    Named(Named<'a>),
    Spread(Spread<'a>),
}

impl<'a> Spread<'a> {
    /// The sink identifier, if present.
    ///
    /// This should only be accessed if this `Spread` is contained in a
    /// `Param` or binding `DestructuringItem`.
    pub fn sink_ident(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    /// The sink expressions, if present.
    ///
    /// This should only be accessed if this `Spread` is contained in a
    /// `DestructuringItem`.
    pub fn sink_expr(self) -> Option<Expr<'a>> {
        self.0.try_cast_first()
    }
}

impl<'a> AstNode<'a> for DestructuringItem<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::Named => Some(Self::Named(Named::from_untyped(node)?)),
            SyntaxKind::Spread => Some(Self::Spread(Spread(node))),
            _ => node.cast().map(Self::Pattern),
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Self::Named(n) => n.to_untyped(),
            Self::Pattern(p) => p.to_untyped(),
            Self::Spread(s) => s.to_untyped(),
        }
    }
}

node! {
    struct IsExpression
}

impl<'a> IsExpression<'a> {
    /// The expression before `is`.
    pub fn expr(self) -> Expr<'a> {
        expr_in(
            self.0,
            crate::ast::before(self.0, |kind| kind == SyntaxKind::IsKW),
        )
    }

    /// The pattern after `is`.
    pub fn pattern(self) -> Pattern<'a> {
        pattern_in(self.0, after(self.0, |kind| kind == SyntaxKind::IsKW))
    }

    pub fn is_span(self) -> Span {
        self.0
            .children()
            .find_map(|n| (n.kind() == SyntaxKind::IsKW).then(|| n.span()))
            .expect("IsExpression must contain an `is` keyword")
    }
}
