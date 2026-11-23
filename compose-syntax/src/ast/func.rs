//! Function, interface, parameter, and closure views.

use crate::ast::pattern::Pattern;
use crate::ast::ty::{Type, TypeParams};
use crate::ast::{AstNode, CodeBlock, Expr, Ident, Statement, node};
use crate::kind::SyntaxKind;
use crate::{Span, SyntaxNode};

node! {
    struct Lambda
}

impl<'a> Lambda<'a> {
    pub fn imports(self) -> impl Iterator<Item = crate::ast::UseDecl<'a>> {
        self.0
            .children()
            .skip_while(|node| node.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }
    pub fn params(self) -> Params<'a> {
        self.0.cast_first()
    }

    pub fn statements(self) -> impl Iterator<Item = Statement<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }

    pub fn items(self) -> impl Iterator<Item = FnItem<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }

    pub fn classes(self) -> impl Iterator<Item = crate::ast::ClassDecl<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }

    pub fn interfaces(self) -> impl Iterator<Item = crate::ast::InterfaceDecl<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }

    pub fn implementations(self) -> impl Iterator<Item = crate::ast::ImplBlock<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }

    pub fn extensions(self) -> impl Iterator<Item = crate::ast::ExtensionDecl<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::Arrow)
            .filter_map(SyntaxNode::cast)
    }
}

node! {
    struct FnItem
}

impl<'a> FnItem<'a> {
    /// Whether this member requires type-directed interface evidence.
    pub fn is_concrete(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::ConcreteKW)
    }

    /// Returns inline parameter bounds followed by `where` clause items.
    pub fn bounds(self) -> Vec<crate::ast::Bound<'a>> {
        crate::ast::implementation::declared_bounds(self.0)
    }
    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }

    pub fn documentation(self) -> Option<ecow::EcoString> {
        crate::ast::documentation(self.0)
    }

    /// Returns the function name, using a placeholder if parser recovery omitted it.
    /// Use [`Self::try_name`] when handling incomplete syntax.
    pub fn name(self) -> Ident<'a> {
        self.try_name().unwrap_or_default()
    }

    /// Returns the function name, if the parser produced one.
    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn type_params(self) -> TypeParams<'a> {
        self.0.cast_first()
    }

    pub fn params(self) -> Params<'a> {
        self.0.cast_first()
    }

    pub fn return_type(self) -> Option<Type<'a>> {
        self.0.children().rev().find_map(SyntaxNode::cast)
    }

    /// Returns the function body, using a placeholder if parser recovery omitted it.
    /// Use [`Self::try_body`] when handling incomplete syntax.
    pub fn body(self) -> CodeBlock<'a> {
        self.try_body().unwrap_or_default()
    }

    /// Returns the function body, if the parser produced one.
    pub fn try_body(self) -> Option<CodeBlock<'a>> {
        self.0.try_cast_first()
    }
}

node! {
    struct Params
}

impl<'a> Params<'a> {
    pub fn children(self) -> impl DoubleEndedIterator<Item = Param<'a>> {
        self.0.cast_children()
    }
}

node! {
    struct Param
}

impl<'a> Param<'a> {
    pub fn is_variadic(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::Ellipsis)
    }

    pub fn name(self) -> Option<Ident<'a>> {
        match self.kind() {
            ParamKind::Defaulted(named) => Some(named.name()),
            ParamKind::Pos(Pattern::Single(Expr::Ident(name))) => Some(name),
            _ => None,
        }
    }
    /// The parameter's pattern or default pair.
    pub fn kind(self) -> ParamKind<'a> {
        let children = self.0.children().as_slice();
        children
            .iter()
            .find_map(SyntaxNode::cast)
            .unwrap_or_else(|| ParamKind::Pos(crate::ast::pattern_in(self.0, children)))
    }

    pub fn type_annotation(self) -> Option<Type<'a>> {
        fn find_type(node: &SyntaxNode) -> Option<Type<'_>> {
            node.cast().or_else(|| node.children().find_map(find_type))
        }

        self.0.children().find_map(find_type)
    }

    pub fn is_mut(self) -> bool {
        self.0.children().any(|n| n.kind() == SyntaxKind::MutKW)
    }

    pub fn mut_span(self) -> Option<Span> {
        self.0
            .children()
            .find(|n| n.kind() == SyntaxKind::MutKW)
            .map(|n| n.span())
    }
}

#[derive(Debug)]
pub enum ParamKind<'a> {
    // A positional parameter `x`
    Pos(Pattern<'a>),
    /// A parameter with a default expression, such as `help = "try it like this"`.
    Defaulted(Named<'a>),
}

impl<'a> AstNode<'a> for ParamKind<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::Named => Some(Self::Defaulted(Named::from_untyped(node)?)),
            _ => node.cast().map(Self::Pos),
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Self::Defaulted(n) => n.to_untyped(),
            Self::Pos(p) => p.to_untyped(),
        }
    }
}

node! {
    struct Underscore
}

node! {
    struct Named
}

impl<'a> Named<'a> {
    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// The value after the last `:` or `=`.
    pub fn expr(self) -> Expr<'a> {
        crate::ast::expr_in(self.0, crate::ast::after_last(self.0, is_named_separator))
    }

    /// The right hand of the pair as a pattern.
    ///
    /// This should only be used in `destructuring`
    pub fn pattern(self) -> Pattern<'a> {
        crate::ast::pattern_in(self.0, crate::ast::after_last(self.0, is_named_separator))
    }
}

/// Returns whether `kind` separates a name from its value in a [`Named`] pair.
///
/// An argument and a destructuring item use `:`; a parameter default uses `=` after an
/// optional `: Type`.
fn is_named_separator(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::Colon | SyntaxKind::Eq)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;
    use crate::ast::FuncCall;
    use crate::ast::binary::{BinOp, Binary};
    use crate::ast::ty::{Type, TypeParam};

    #[test]
    fn trailing_lambda() {
        assert_ast!(
            r#"
            foo() { a => a + b; }
            "#,
            call as FuncCall {
                with callee: Ident = call.callee() => {
                    assert_eq!(callee.get(), "foo");
                }
                call.args().items() => [
                    trailing_lambda as Lambda {
                        with params: Params = trailing_lambda.params() => {
                            params.children() => [
                                param as Param {
                                    with pat: Pattern = param.kind() => {
                                        with ident: Ident = pat => {
                                            assert_eq!(ident.get(), "a");
                                        }
                                    }
                                }
                            ]
                        }

                        trailing_lambda.statements() => [
                            binary as Binary {
                                with lhs: Ident = binary.lhs() => {
                                    assert_eq!(lhs.get(), "a");
                                }
                                with rhs: Ident = binary.rhs() => {
                                    assert_eq!(rhs.get(), "b");
                                }
                                assert_eq!(binary.op(), BinOp::Add);
                            }
                        ]
                    }
                ]
            }
        )
    }

    #[test]
    fn fn_item() {
        assert_ast!(
            r#"
            fn add<T>(a: T, b: T) -> T { a + b }
            "#,
            item as FnItem {
                with name: Ident = item.name() => {
                    assert_eq!(name.get(), "add");
                }
                item.type_params().items() => [
                    ty as TypeParam {
                        with ident: Ident = ty.name() => {
                            assert_eq!(ident.get(), "T");
                        }
                    }
                ]
                with params: Params = item.params() => {
                    params.children() => [
                        param as Param {
                            with pat: Pattern = param.kind() => {
                                with ident: Ident = pat => {
                                    assert_eq!(ident.get(), "a");
                                }
                            }
                        }
                        param as Param {
                            with pat: Pattern = param.kind() => {
                                with ident: Ident = pat => {
                                    assert_eq!(ident.get(), "b");
                                }
                            }
                        }
                    ]
                }
                with return_type: Type = item.return_type().unwrap() => {
                    with ident: Ident = return_type.ident() => {
                        assert_eq!(ident.get(), "T");
                    }
                }
                with body: CodeBlock = item.body() => {
                    body.statements() => [
                        binary as Binary {
                            with lhs: Ident = binary.lhs() => {
                                assert_eq!(lhs.get(), "a");
                            }
                            with rhs: Ident = binary.rhs() => {
                                assert_eq!(rhs.get(), "b");
                            }
                            assert_eq!(binary.op(), BinOp::Add);
                        }
                    ]
                }
            }
        )
    }

    #[test]
    fn documentation_crosses_blank_lines_and_ordinary_comments() {
        let source = crate::Source::from_string(
            "docs.cmps",
            "/// First line.\n\n// This does not end the documentation.\n\n/// Second line.\n\nfn documented() -> () {}",
        );
        let item = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<FnItem>)
            .expect("function item");

        assert_eq!(
            item.documentation().as_deref(),
            Some("First line.\nSecond line.")
        );
    }
}
