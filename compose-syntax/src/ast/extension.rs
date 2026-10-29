//! Named extension-declaration views.

use crate::SyntaxNode;
use crate::ast::macros::node;
use crate::ast::ty::{Type, TypeArgs};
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

    pub fn type_args(self) -> Option<TypeArgs<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn target(self) -> Type<'a> {
        self.0.cast_last()
    }

    pub fn bounds(self) -> Vec<Bound<'a>> {
        self.0
            .children()
            .find(|node| node.kind() == SyntaxKind::Bounds)
            .map(|node| node.children().filter_map(SyntaxNode::cast).collect())
            .unwrap_or_default()
    }

    pub fn methods(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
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
                .type_args()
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
