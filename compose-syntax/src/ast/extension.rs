//! Named extension-declaration views.

use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeParams};
use crate::ast::{Bound, FnItem, Ident};
use crate::kind::SyntaxKind;

node! { struct ExtensionDecl }

impl<'a> ExtensionDecl<'a> {
    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }

    pub fn name(self) -> Ident<'a> {
        self.0.cast_first()
    }

    /// The extension's name, or `None` when it is missing.
    pub fn try_name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn type_params(self) -> Option<TypeParams<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn target(self) -> Type<'a> {
        self.0.cast_last()
    }

    /// Returns inline parameter bounds followed by `where` clause items.
    pub fn bounds(self) -> Vec<Bound<'a>> {
        crate::ast::implementation::declared_bounds(self.0)
    }

    pub fn methods(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.cast_children()
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn exposes_generic_extension_shape() {
        let source = crate::Source::from_string(
            "extension.cmps",
            "pub extension<T> VecFallback for Vec<T> where T: Display { pub fn fallback(self, value: T) -> T { value } }",
        );
        assert!(source.root_node().errors().is_empty());
        let module = source
            .root_node()
            .cast::<crate::ast::ModuleContents<'_>>()
            .expect("module");
        let extension = module.extensions().next().expect("extension");

        assert!(extension.is_public());
        assert_eq!(extension.name().as_str(), "VecFallback");
        assert_eq!(
            extension
                .type_params()
                .expect("type arguments")
                .items()
                .count(),
            1
        );
        assert_eq!(extension.target().ident().as_str(), "Vec");
        assert_eq!(extension.bounds().len(), 1);
        assert_eq!(extension.methods().count(), 1);
    }
}
