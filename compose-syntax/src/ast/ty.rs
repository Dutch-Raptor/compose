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
node! { struct ProjectionType }

/// One parser-classified syntactic type expression.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub enum Type<'a> {
    Named(NamedType<'a>),
    Unit(UnitType<'a>),
    Never(NeverType<'a>),
    Function(FunctionType<'a>),
    Infer(InferType<'a>),
    Missing(MissingType<'a>),
    Projection(ProjectionType<'a>),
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
            SyntaxKind::ProjectionType => {
                Some(Self::Projection(ProjectionType::from_untyped(node)?))
            }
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
            Self::Projection(ty) => ty.to_untyped(),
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

    /// Returns the annotation name, using a placeholder if parser recovery omitted it.
    /// Use [`Self::try_ident`] when handling incomplete syntax.
    pub fn ident(self) -> Ident<'a> {
        self.try_ident().unwrap_or_default()
    }

    /// Returns the annotation name, if the parser produced one.
    pub fn try_ident(self) -> Option<Ident<'a>> {
        self.to_untyped().cast_children().next_back()
    }

    pub fn path(self) -> impl DoubleEndedIterator<Item = Ident<'a>> {
        self.to_untyped().cast_children()
    }

    pub fn args(self) -> Option<TypeArgs<'a>> {
        self.to_untyped().try_cast_last()
    }
}

impl<'a> NamedType<'a> {
    pub fn ident(self) -> Ident<'a> {
        self.0.cast_last()
    }

    pub fn args(self) -> Option<TypeArgs<'a>> {
        self.0.try_cast_last()
    }
}

impl<'a> FunctionType<'a> {
    pub fn parameters(self) -> FunctionTypeParameters<'a> {
        self.0.cast_first()
    }

    pub fn result(self) -> Option<Type<'a>> {
        self.0.cast_children().next_back()
    }
}

/// An explicitly qualified projection such as `<T as Iterator>::Item`.
impl<'a> ProjectionType<'a> {
    fn qualifier(self) -> crate::ast::QualifiedType<'a> {
        self.0.cast_first()
    }

    /// Returns the projected type, or a missing type if parser recovery omitted it.
    pub fn target(self) -> Type<'a> {
        self.qualifier().target()
    }

    /// Returns the qualifying interface, or a missing type if parser recovery omitted it.
    pub fn interface(self) -> Type<'a> {
        self.qualifier().interface().unwrap_or_default()
    }

    /// Returns the projected member name, if the parser produced one.
    pub fn try_member(self) -> Option<Ident<'a>> {
        self.0.try_cast_last()
    }
}

node! {
    struct TypeParams
}

impl<'a> TypeParams<'a> {
    /// Iterates the declared parameters, each of which has a name.
    ///
    /// A recovery fragment without a name, as in `<T<Int>>`, is omitted; its parse error
    /// remains in the tree.
    pub fn items(self) -> impl DoubleEndedIterator<Item = TypeParam<'a>> {
        self.0
            .cast_children()
            .filter(|parameter: &TypeParam<'a>| parameter.0.try_cast_first::<Ident>().is_some())
    }
}

node! {
    struct TypeParam
}

impl<'a> TypeParam<'a> {
    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    pub fn bounds(self) -> impl DoubleEndedIterator<Item = BoundRequirement<'a>> {
        self.0.cast_children()
    }
}

node! { struct Bound }

node! { struct BoundRequirement }
impl<'a> BoundRequirement<'a> {
    pub fn is_concrete(self) -> bool {
        self.0
            .children()
            .any(|n| n.kind() == SyntaxKind::ConcreteKW)
    }

    pub fn ty(self) -> Type<'a> {
        self.0.cast_last()
    }
}

node! {
    struct TypeArgs
}

impl<'a> TypeArgs<'a> {
    /// Iterates positional arguments, excluding associated type bindings.
    pub fn items(self) -> impl DoubleEndedIterator<Item = Type<'a>> {
        self.0.cast_children()
    }

    /// Iterates named associated type bindings, excluding positional arguments.
    pub fn bindings(self) -> impl DoubleEndedIterator<Item = AssociatedTypeBinding<'a>> {
        self.0.cast_children()
    }
}

node! { struct AssociatedTypeBinding }

/// One `Member = Type` equality within an interface's type arguments.
impl<'a> AssociatedTypeBinding<'a> {
    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// Returns the bound type, or a missing type if parser recovery omitted it.
    pub fn ty(self) -> Type<'a> {
        self.0.cast_last()
    }
}

node! {
    struct FunctionTypeParameters
}

impl<'a> FunctionTypeParameters<'a> {
    pub fn iter(self) -> impl DoubleEndedIterator<Item = FunctionTypeParameter<'a>> {
        self.0.cast_children()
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
            function.return_type().expect("return"),
            Type::Unit(_)
        ));
        let param = function.params().children().next().expect("parameter");
        let Type::Function(function_ty) = param.type_annotation().expect("annotation") else {
            panic!("function annotation")
        };
        assert_eq!(function_ty.parameters().iter().count(), 1);
        assert!(matches!(
            function_ty.result().expect("result"),
            Type::Unit(_)
        ));
    }

    #[test]
    fn type_params_omit_recovery_fragments_without_a_name() {
        let source = crate::Source::from_string("params.cmps", "fn f<T<Int>>() {}");
        assert!(!source.root_node().errors().is_empty());
        let function = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<crate::ast::FnItem>)
            .expect("function");
        let parameters = function.type_params();
        let fragments = parameters
            .to_untyped()
            .children()
            .filter(|node| node.kind() == SyntaxKind::TypeParam)
            .count();
        let names: Vec<_> = parameters
            .items()
            .map(|parameter| parameter.name().get().clone())
            .collect();
        assert!(names.len() < fragments, "{names:?} of {fragments}");
        assert!(names.iter().all(|name| !name.is_empty()));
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
