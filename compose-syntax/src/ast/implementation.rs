//! Inherent and interface implementation-block views.

use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeParam, TypeParams};
use crate::ast::{AstNode, FnItem, Ident};
use crate::{SyntaxKind, SyntaxNode};

node! {
    struct ImplBlock
}

impl<'a> ImplBlock<'a> {
    pub fn type_params(self) -> Option<TypeParams<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn target(self) -> Type<'a> {
        self.0.cast_children().next_back().unwrap_or_default()
    }

    pub fn interface(self) -> Option<Type<'a>> {
        self.0
            .children()
            .rev()
            .skip_while(|node| node.kind() != SyntaxKind::ForKW)
            .find_map(SyntaxNode::cast)
    }

    /// Returns inline parameter bounds followed by `where` clause items.
    pub fn bounds(self) -> Vec<Bound<'a>> {
        declared_bounds(self.0)
    }

    pub fn methods(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.cast_children()
    }

    pub fn associated_types(self) -> impl DoubleEndedIterator<Item = AssociatedType<'a>> {
        self.0.cast_children()
    }
}

node! { struct AssociatedType }
impl<'a> AssociatedType<'a> {
    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// Returns the assigned member name, if the parser produced one.
    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn ty(self) -> Type<'a> {
        self.0.cast_last()
    }
}

node! { struct InterfaceDecl }
impl<'a> InterfaceDecl<'a> {
    pub fn documentation(self) -> Option<ecow::EcoString> {
        crate::ast::documentation(self.0)
    }

    pub fn type_params(self) -> Option<TypeParams<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    /// Returns inline parameter bounds followed by `where` clause items.
    pub fn bounds(self) -> Vec<Bound<'a>> {
        declared_bounds(self.0)
    }

    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }

    pub fn name(self) -> crate::ast::Ident<'a> {
        self.0.cast_first()
    }

    pub fn try_name(self) -> Option<crate::ast::Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn methods(self) -> impl Iterator<Item = FnItem<'a>> {
        self.0.cast_children()
    }

    pub fn associated_types(self) -> impl Iterator<Item = AssociatedTypeDecl<'a>> {
        self.0.cast_children()
    }
}

node! { struct AssociatedTypeDecl }
impl<'a> AssociatedTypeDecl<'a> {
    pub fn documentation(self) -> Option<ecow::EcoString> {
        crate::ast::documentation(self.0)
    }

    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// Returns the declared member name, if the parser produced one.
    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }
}

node! { struct Bounds }

impl<'a> Bounds<'a> {
    /// Iterates the clause's named items; a recovery fragment without a subject is omitted.
    pub fn items(self) -> impl DoubleEndedIterator<Item = Bound<'a>> {
        self.0
            .cast_children()
            .filter_map(|parameter| Bound::new(parameter, false))
    }
}

/// Collects a declaration's interface bounds: those written on its generic parameters in
/// parameter order, followed by the items of its `where` clause.
pub(crate) fn declared_bounds(declaration: &SyntaxNode) -> Vec<Bound<'_>> {
    let inline = declaration
        .children()
        .filter_map(SyntaxNode::cast::<TypeParams<'_>>)
        .flat_map(TypeParams::items)
        .filter_map(|parameter| Bound::new(parameter, true))
        .filter(|bound| bound.requirements().next().is_some());
    let clause = declaration
        .children()
        .filter_map(SyntaxNode::cast::<Bounds<'_>>)
        .flat_map(Bounds::items);
    inline.chain(clause).collect()
}

/// One interface bound: a subject type and the interfaces it must implement.
///
/// The subject is a single name, such as a generic parameter, `Self`, or a nominal type.
#[derive(Debug, Clone, Copy)]
pub struct Bound<'a> {
    /// Shared syntax of `T: A + B`, whether written inline or in a `where` clause.
    parameter: TypeParam<'a>,
    /// Whether the subject is the declaration of a generic parameter, as in `<T: A>`.
    inline: bool,
}

/// One applied interface required by a bound.
#[derive(Debug, Clone, Copy)]
pub struct BoundRequirement<'a> {
    pub interface: Type<'a>,
    pub is_concrete: bool,
}

impl<'a> Bound<'a> {
    /// Returns `None` for a recovery fragment whose subject the parser omitted.
    fn new(parameter: TypeParam<'a>, inline: bool) -> Option<Self> {
        parameter
            .to_untyped()
            .try_cast_first::<Ident<'a>>()
            .map(|_| Self { parameter, inline })
    }

    pub fn subject(self) -> Ident<'a> {
        self.parameter.name()
    }

    /// Reports whether this bound is written on a generic parameter's declaration
    /// rather than in a `where` clause.
    pub fn is_inline(self) -> bool {
        self.inline
    }

    pub fn span(self) -> crate::Span {
        self.parameter.span()
    }

    pub fn interfaces(self) -> impl Iterator<Item = Type<'a>> {
        self.requirements().map(|requirement| requirement.interface)
    }

    /// Each `concrete` qualifier belongs to the applied interface it precedes.
    pub fn requirements(self) -> impl Iterator<Item = BoundRequirement<'a>> {
        self.parameter
            .bounds()
            .map(|requirement| BoundRequirement {
                interface: requirement.ty(),
                is_concrete: requirement.is_concrete(),
            })
    }
}

#[cfg(test)]
mod tests {
    use itertools::concat;

    use crate::Source;

    #[test]
    fn parses_applied_interface_and_per_bound_concrete_members() {
        let source = crate::Source::from_string(
            "interfaces.cmps",
            r#"
            interface Convert<T> where T: Named + concrete From<Int> {
                fn name(self) -> String;
                concrete fn from(value: T) -> Self;
                concrete fn map<U>(self, value: U) -> T where U: concrete Named;
            }
            impl<T> Convert<T> for Box<T> where T: concrete Named {
                concrete fn from(value: T) -> Self { Self { value } }
            }
        "#,
        );
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let code = source
            .root_node()
            .cast::<crate::ast::ModuleContents>()
            .unwrap();
        let interface = code.interfaces().next().unwrap();
        assert_eq!(interface.type_params().unwrap().items().count(), 1);
        let requirements: Vec<_> = interface.bounds()[0].requirements().collect();
        assert_eq!(requirements.len(), 2);
        assert!(!requirements[0].is_concrete);
        assert!(requirements[1].is_concrete);
        assert_eq!(requirements[1].interface.ident().as_str(), "From");
        let methods: Vec<_> = interface.methods().collect();
        assert!(!methods[0].is_concrete());
        assert!(methods[1].is_concrete());
        assert!(
            methods[2].bounds()[0]
                .requirements()
                .next()
                .unwrap()
                .is_concrete
        );
        assert!(
            code.implementations()
                .next()
                .unwrap()
                .methods()
                .next()
                .unwrap()
                .is_concrete()
        );
    }

    #[test]
    fn parses_generic_inherent_implementation_members() {
        let source = crate::Source::from_string(
            "impl.cmps",
            "impl<T> Box<T> { pub fn get(self) -> T { self.value } fn make(value: T) -> Self { Self { value } } }",
        );
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let implementation = source
            .root_node()
            .cast::<crate::ast::ModuleContents>()
            .unwrap()
            .implementations()
            .next()
            .unwrap();
        assert_eq!(implementation.type_params().unwrap().items().count(), 1);
        assert_eq!(implementation.target().ident().as_str(), "Box");
        let methods: Vec<_> = implementation.methods().collect();
        assert_eq!(methods.len(), 2);
        assert!(methods[0].is_public());
        assert!(!methods[1].is_public());
    }

    #[test]
    fn parses_associated_type() {
        let source = Source::from_string("assoc.cmps", "interface I { type Foo; }");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let interface = source
            .root_node()
            .cast::<crate::ast::ModuleContents>()
            .unwrap()
            .interfaces()
            .next()
            .unwrap();

        let collect: Vec<_> = interface.associated_types().collect();
        assert_eq!(collect.len(), 1);
        assert_eq!(collect[0].name().get(), "Foo");
    }
}
