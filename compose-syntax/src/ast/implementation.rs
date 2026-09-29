use crate::SyntaxNode;
use crate::ast::FnItem;
use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeArgs};

node! {
    struct ImplBlock
}

impl<'a> ImplBlock<'a> {
    pub fn type_args(self) -> Option<TypeArgs<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn target(self) -> Type<'a> {
        self.0.cast_first()
    }

    pub fn methods(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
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
