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

node! { struct Bound }
impl<'a> Bound<'a> {
    pub fn subject(self) -> Type<'a> {
        self.0.cast_first()
    }
    pub fn interfaces(self) -> impl Iterator<Item = Type<'a>> {
        self.0.children().filter_map(SyntaxNode::cast).skip(1)
    }
}

#[cfg(test)]
mod tests {
    use crate::ast::Code;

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
            .cast::<Code>()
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
