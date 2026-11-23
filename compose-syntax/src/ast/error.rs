//! The view of an error that stands where the grammar requires an expression or pattern,
//! and the slot lookups that produce it.
//!
//! A slot is the run of a node's children where the grammar puts one required piece, such
//! as the operand after a binary operator. Accessors look up their piece within its slot,
//! so a missing piece never makes an accessor return a sibling in its place.

use crate::ast::{AstNode, Expr, Pattern};
use crate::kind::SyntaxKind;
use crate::node::{SyntaxError, SyntaxNode};

/// Typed view of a syntax error that stands for a missing or unparsable expression or
/// pattern.
///
/// Only the slot accessors of other views produce one, so it always fills a place where
/// the grammar requires a piece, and the parser reported an error there. It wraps that
/// error's node, or, in the one case where the error lies before the node that owns the
/// slot, the owner. The [`Expr`] and [`Pattern`] casts do not accept error nodes, so list
/// views, which cast every child, still skip the errors between their elements.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ErrorNode<'a>(&'a SyntaxNode);

impl<'a> AstNode<'a> for ErrorNode<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        (node.kind() == SyntaxKind::Error && node.erroneous()).then_some(Self(node))
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        self.0
    }
}

impl<'a> ErrorNode<'a> {
    /// Returns the error the parser reported for the missing piece, or `None` when it was
    /// reported before the node that owns the slot.
    pub fn error(self) -> Option<&'a SyntaxError> {
        self.0.as_error()
    }

    /// Returns the error that stands for an empty slot of `owner`.
    ///
    /// A slot is empty when the error for its piece merged into an earlier error at the same
    /// position, which is then the last error reported inside `owner`. When that error lies
    /// before `owner`, the owner itself stands in; the corpus harness has not found that
    /// case.
    fn standing_for(owner: &'a SyntaxNode) -> Self {
        last_error(owner).unwrap_or(Self(owner))
    }
}

/// Returns the last error reported inside `node`, searching its subtree from the end.
fn last_error(node: &SyntaxNode) -> Option<ErrorNode<'_>> {
    node.children()
        .rev()
        .filter(|child| child.erroneous())
        .find_map(|child| ErrorNode::from_untyped(child).or_else(|| last_error(child)))
}

/// Returns the expression in `slot`, a run of `owner`'s children.
///
/// The first expression in the slot is the piece. Without one, the slot's first error
/// stands for it, since an error before a piece is about something else, such as a missing
/// delimiter. An empty slot yields the error that stands for it.
pub(crate) fn expr_in<'a>(owner: &'a SyntaxNode, slot: &'a [SyntaxNode]) -> Expr<'a> {
    slot.iter()
        .find_map(SyntaxNode::cast)
        .unwrap_or_else(|| Expr::Error(error_in(owner, slot)))
}

/// Returns the pattern in `slot`, a run of `owner`'s children, as [`expr_in`] does for an
/// expression.
pub(crate) fn pattern_in<'a>(owner: &'a SyntaxNode, slot: &'a [SyntaxNode]) -> Pattern<'a> {
    slot.iter()
        .find_map(SyntaxNode::cast)
        .unwrap_or_else(|| Pattern::Error(error_in(owner, slot)))
}

/// Returns the error that stands for the missing piece of `slot`.
fn error_in<'a>(owner: &'a SyntaxNode, slot: &'a [SyntaxNode]) -> ErrorNode<'a> {
    slot.iter()
        .find_map(SyntaxNode::cast)
        .unwrap_or_else(|| ErrorNode::standing_for(owner))
}

/// Returns the children of `node` that precede the first child matching `delimiter`, or
/// all of them when none matches.
pub(crate) fn before(node: &SyntaxNode, delimiter: impl Fn(SyntaxKind) -> bool) -> &[SyntaxNode] {
    let children = node.children().as_slice();
    let end = children
        .iter()
        .position(|child| delimiter(child.kind()))
        .unwrap_or(children.len());
    &children[..end]
}

/// Returns the children of `node` that follow the first child matching `delimiter`, or none
/// when none matches.
pub(crate) fn after(node: &SyntaxNode, delimiter: impl Fn(SyntaxKind) -> bool) -> &[SyntaxNode] {
    let children = node.children().as_slice();
    children
        .iter()
        .position(|child| delimiter(child.kind()))
        .map_or(&[], |at| &children[at + 1..])
}

/// Returns the children of `node` that follow the last child matching `delimiter`, or none
/// when none matches.
pub(crate) fn after_last(
    node: &SyntaxNode,
    delimiter: impl Fn(SyntaxKind) -> bool,
) -> &[SyntaxNode] {
    let children = node.children().as_slice();
    children
        .iter()
        .rposition(|child| delimiter(child.kind()))
        .map_or(&[], |at| &children[at + 1..])
}

/// Returns the children of `node` between the first `open` and the next `close` after it;
/// a missing `close` extends the slot to the end.
pub(crate) fn between(node: &SyntaxNode, open: SyntaxKind, close: SyntaxKind) -> &[SyntaxNode] {
    let rest = after(node, |kind| kind == open);
    let end = rest
        .iter()
        .position(|child| child.kind() == close)
        .unwrap_or(rest.len());
    &rest[..end]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{
        Arg, Assignment, Binary, FieldAccess, FuncCall, IndexAccess, LetBinding, Parenthesized,
        Statement, Unary,
    };
    use crate::test_utils::test_parse;

    /// Returns the first child of `root` that casts to `T`.
    fn first<'a, T: AstNode<'a>>(root: &'a SyntaxNode) -> T {
        root.children()
            .find_map(SyntaxNode::cast)
            .expect("the body has a node of the requested kind")
    }

    #[test]
    fn missing_binary_operand_is_an_error_not_the_other_operand() {
        let root = test_parse("1 +");
        let binary: Binary = first(&root);
        assert!(matches!(binary.lhs(), Expr::Int(_)));
        assert!(matches!(binary.rhs(), Expr::Error(error) if error.error().is_some()));
    }

    #[test]
    fn missing_operands_inside_delimiters_are_errors() {
        let root = test_parse("-");
        assert!(matches!(first::<Unary>(&root).expr(), Expr::Error(_)));

        let root = test_parse("a[]");
        let index: IndexAccess = first(&root);
        assert!(matches!(index.target(), Expr::Ident(_)));
        assert!(matches!(index.index(), Expr::Error(_)));

        let root = test_parse("(1 + )");
        let inner = first::<Parenthesized>(&root).expr();
        let Expr::Binary(binary) = inner else {
            panic!("expected the binary inside the parentheses, got {inner:?}");
        };
        assert!(matches!(binary.rhs(), Expr::Error(_)));

        let root = test_parse("a = ");
        let assignment: Assignment = first(&root);
        assert!(matches!(assignment.lhs(), Expr::Ident(_)));
        assert!(matches!(assignment.rhs(), Expr::Error(_)));
    }

    #[test]
    fn let_initializer_distinguishes_absent_from_erroneous() {
        let root = test_parse("let x;");
        assert!(first::<LetBinding>(&root).initial_value().is_none());

        let root = test_parse("let x = ;");
        let binding: LetBinding = first(&root);
        assert!(matches!(binding.initial_value(), Some(Expr::Error(_))));
        assert!(matches!(binding.pattern(), Pattern::Single(Expr::Ident(_))));

        let root = test_parse("let x = 4;");
        let value = first::<LetBinding>(&root).initial_value();
        assert!(matches!(value, Some(Expr::Int(int)) if int.get() == 4));
    }

    #[test]
    fn missing_let_pattern_is_an_error() {
        let root = test_parse("let = 4;");
        let binding: LetBinding = first(&root);
        assert!(matches!(binding.pattern(), Pattern::Error(_)));
        assert!(matches!(binding.initial_value(), Some(Expr::Int(_))));
    }

    #[test]
    fn error_nodes_are_not_list_elements() {
        let root = test_parse("1 +");
        assert_eq!(root.cast_children::<Statement>().count(), 1);
        let binary: Binary = first(&root);
        let Expr::Error(error) = binary.rhs() else {
            panic!("expected an error operand");
        };
        assert!(error.to_untyped().cast::<Expr>().is_none());
    }

    #[test]
    fn an_empty_argument_slot_keeps_the_written_arity() {
        let root = test_parse("f(1, , 3)");
        let args: Vec<_> = first::<FuncCall>(&root).args().items().collect();
        assert_eq!(args.len(), 3);
        assert!(matches!(args[1], Arg::Pos(Expr::Error(_))));

        let root = test_parse("f(1, 2)");
        assert_eq!(first::<FuncCall>(&root).args().items().count(), 2);
    }

    #[test]
    fn a_missing_field_name_is_absent() {
        let root = test_parse("a.");
        assert!(first::<FieldAccess>(&root).try_field().is_none());

        let root = test_parse("a.b");
        let field = first::<FieldAccess>(&root).try_field();
        assert_eq!(
            field.map(|field| field.as_str().to_owned()),
            Some("b".to_owned())
        );
    }
}
