//! Inherent and interface implementation-block views.

use crate::ast::FnItem;
use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeArgs};
use crate::{SyntaxKind, SyntaxNode};

node! {
    struct ImplBlock
}

impl<'a> ImplBlock<'a> {
    pub fn type_args(self) -> Option<TypeArgs<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn target(self) -> Type<'a> {
        self.0
            .children()
            .filter_map(SyntaxNode::cast)
            .next_back()
            .unwrap_or_default()
    }

    pub fn interface(self) -> Option<Type<'a>> {
        self.0
            .children()
            .any(|node| node.kind() == crate::SyntaxKind::ForKW)
            .then(|| self.0.cast_first())
    }

    pub fn bounds(self) -> Vec<Bound<'a>> {
        self.0
            .children()
            .find(|node| node.kind() == crate::SyntaxKind::Bounds)
            .map(|node| node.children().filter_map(SyntaxNode::cast).collect())
            .unwrap_or_default()
    }

    pub fn methods(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! { struct InterfaceDecl }
impl<'a> InterfaceDecl<'a> {
    pub fn type_args(self) -> Option<TypeArgs<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn bounds(self) -> Vec<Bound<'a>> {
        self.0
            .children()
            .find(|node| node.kind() == SyntaxKind::Bounds)
            .map(|node| node.children().filter_map(SyntaxNode::cast).collect())
            .unwrap_or_default()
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
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! { struct Bounds }

impl<'a> Bounds<'a> {
    pub fn items(self) -> impl DoubleEndedIterator<Item = Bound<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! { struct Bound }

/// One applied interface required by a `where` bound.
#[derive(Debug, Clone, Copy)]
pub struct BoundRequirement<'a> {
    pub interface: Type<'a>,
    pub is_concrete: bool,
}

impl<'a> Bound<'a> {
    pub fn subject(self) -> Type<'a> {
        self.0.cast_first()
    }
    pub fn interfaces(self) -> impl Iterator<Item = Type<'a>> {
        self.requirements().map(|requirement| requirement.interface)
    }

    /// Each qualifier belongs to the following applied interface, not the subject.
    pub fn requirements(self) -> impl Iterator<Item = BoundRequirement<'a>> {
        let mut subject = true;
        let mut concrete = false;
        self.0.children().filter_map(move |node| {
            if node.kind() == SyntaxKind::ConcreteKW {
                concrete = true;
            }
            let ty = node.cast::<Type<'a>>()?;
            if subject {
                subject = false;
                return None;
            }
            Some(BoundRequirement {
                interface: ty,
                is_concrete: std::mem::take(&mut concrete),
            })
        })
    }
}

#[cfg(test)]
mod tests {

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
        assert_eq!(interface.type_args().unwrap().items().count(), 1);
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
        assert_eq!(implementation.type_args().unwrap().items().count(), 1);
        assert_eq!(implementation.target().ident().as_str(), "Box");
        let methods: Vec<_> = implementation.methods().collect();
        assert_eq!(methods.len(), 2);
        assert!(methods[0].is_public());
        assert!(!methods[1].is_public());
    }
}
