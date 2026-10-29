//! Syntactic type-expression, generic-argument, and where-bound views.

use crate::SyntaxKind;
use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::{AstNode, Ident};

node! { struct NamedType }
node! { struct UnitType }
node! { struct NeverType }
node! { struct FunctionType }
node! { struct InferType }
node! { struct MissingType }

/// One parser-classified syntactic type expression.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub enum Type<'a> {
    Named(NamedType<'a>),
    Unit(UnitType<'a>),
    Never(NeverType<'a>),
    Function(FunctionType<'a>),
    Infer(InferType<'a>),
    Missing(MissingType<'a>),
}

impl<'a> AstNode<'a> for Type<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::NamedType => Some(Self::Named(NamedType::from_untyped(node)?)),
            SyntaxKind::UnitType => Some(Self::Unit(UnitType::from_untyped(node)?)),
            SyntaxKind::NeverType => Some(Self::Never(NeverType::from_untyped(node)?)),
            SyntaxKind::FunctionType => Some(Self::Function(FunctionType::from_untyped(node)?)),
            SyntaxKind::InferType => Some(Self::Infer(InferType::from_untyped(node)?)),
            SyntaxKind::MissingType => Some(Self::Missing(MissingType::from_untyped(node)?)),
            _ => None,
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            Self::Named(ty) => ty.to_untyped(),
            Self::Unit(ty) => ty.to_untyped(),
            Self::Never(ty) => ty.to_untyped(),
            Self::Function(ty) => ty.to_untyped(),
            Self::Infer(ty) => ty.to_untyped(),
            Self::Missing(ty) => ty.to_untyped(),
        }
    }
}

impl Default for Type<'_> {
    fn default() -> Self {
        Self::Missing(MissingType::default())
    }
}

impl<'a> Type<'a> {
    /// Source tokens of this annotation, excluding surrounding trivia which
    /// the concrete syntax tree may include inside wrapper nodes.
    pub fn annotation_span(self) -> crate::Span {
        fn bounds(node: &SyntaxNode) -> Option<crate::Span> {
            if node.kind().is_trivia() {
                return None;
            }
            let mut children = node.children().filter_map(bounds);
            match children.next() {
                Some(first) => Some(crate::Span::join(
                    first,
                    children.next_back().unwrap_or(first),
                )),
                None => Some(node.span()),
            }
        }
        let node = self.to_untyped();
        bounds(node).unwrap_or_else(|| node.span())
    }

    /// Returns the syntactic form recorded by the parser.
    pub fn form(self) -> TypeForm<'a> {
        match self {
            Self::Named(ty) => TypeForm::Named {
                name: ty.ident(),
                arguments: ty.args(),
            },
            Self::Unit(_) => TypeForm::Unit,
            Self::Never(_) => TypeForm::Never,
            Self::Function(ty) => TypeForm::Function {
                parameters: ty.parameters(),
                result: ty.result(),
            },
            Self::Infer(_) => TypeForm::Infer,
            Self::Missing(_) => TypeForm::Missing,
        }
    }
    /// Returns the annotation name, using a placeholder if parser recovery omitted it.
    /// Use [`Self::try_ident`] when handling incomplete syntax.
    pub fn ident(self) -> Ident<'a> {
        self.try_ident().unwrap_or_default()
    }

    /// Returns the annotation name, if the parser produced one.
    pub fn try_ident(self) -> Option<Ident<'a>> {
        self.to_untyped()
            .children()
            .filter_map(SyntaxNode::cast)
            .next_back()
    }

    pub fn path(self) -> impl DoubleEndedIterator<Item = Ident<'a>> {
        self.to_untyped().children().filter_map(SyntaxNode::cast)
    }

    pub fn args(self) -> Option<TypeArgs<'a>> {
        self.to_untyped().try_cast_last()
    }
}

impl<'a> NamedType<'a> {
    fn ident(self) -> Ident<'a> {
        self.0.cast_last()
    }

    fn args(self) -> Option<TypeArgs<'a>> {
        self.0.try_cast_last()
    }
}

impl<'a> FunctionType<'a> {
    fn parameters(self) -> TypeArgs<'a> {
        self.0.cast_first()
    }

    fn result(self) -> Option<Type<'a>> {
        self.0.children().filter_map(SyntaxNode::cast).next_back()
    }
}

/// Syntactic annotation forms, including a recoverable missing type.
#[derive(Debug, Clone, Copy)]
pub enum TypeForm<'a> {
    Named {
        name: Ident<'a>,
        arguments: Option<TypeArgs<'a>>,
    },
    Unit,
    Never,
    Function {
        parameters: TypeArgs<'a>,
        result: Option<Type<'a>>,
    },
    Infer,
    Missing,
}

node! {
    struct TypeArgs
}

impl<'a> TypeArgs<'a> {
    pub fn items(self) -> impl DoubleEndedIterator<Item = Type<'a>> {
        self.0.children().filter_map(|node| {
            node.cast()
                .or_else(|| node.children().find_map(SyntaxNode::cast))
        })
    }

    pub fn function_parameters(self) -> impl Iterator<Item = FunctionTypeParameter<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! {
    struct FunctionTypeParameter
}

impl<'a> FunctionTypeParameter<'a> {
    pub fn is_variadic(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::Ellipsis)
    }

    pub fn is_optional(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::Question)
    }
    pub fn name(self) -> Option<Ident<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn ty(self) -> Type<'a> {
        self.0.cast_first()
    }

    pub fn is_mut(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::MutKW)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;
    use crate::ast::LetBinding;

    #[test]
    fn unit_and_function_annotations_parse_without_errors() {
        let source =
            crate::Source::from_string("types.cmps", "fn apply(f: fn(Int) -> ()) -> () { f(4); }");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node().errors()
        );
        let function = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<crate::ast::FnItem>)
            .expect("function");
        assert!(matches!(
            function.return_type().expect("return").form(),
            TypeForm::Unit
        ));
        let param = function.params().children().next().expect("parameter");
        let TypeForm::Function { parameters, result } =
            param.type_annotation().expect("annotation").form()
        else {
            panic!("function annotation")
        };
        assert_eq!(parameters.items().count(), 1);
        assert!(matches!(result.expect("result").form(), TypeForm::Unit));
    }

    #[test]
    fn type_annotation() {
        assert_ast!(
            "let xs: Map<Str, Array<Int>> = []",
            binding as LetBinding {
                with ty: Type = binding.type_annotation().unwrap() => {
                    with ident: Ident = ty.ident() => {
                        assert_eq!(ident.get(), "Map");
                    }
                    ty.args().unwrap().items() => [
                        arg as Type {
                            with ident: Ident = arg.ident() => {
                                assert_eq!(ident.get(), "Str");
                            }
                            assert!(arg.args().is_none());
                        }
                        arg as Type {
                            with ident: Ident = arg.ident() => {
                                assert_eq!(ident.get(), "Array");
                            }
                            arg.args().unwrap().items() => [
                                inner as Type {
                                    with ident: Ident = inner.ident() => {
                                        assert_eq!(ident.get(), "Int");
                                    }
                                    assert!(inner.args().is_none());
                                }
                            ]
                        }
                    ]
                }
            }
        )
    }
}
