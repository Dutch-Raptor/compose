//! Module contents, declarations, and structured `use` tree views.

use crate::ast::macros::node;
use crate::ast::{
    AstNode, ClassDecl, Expr, ExtensionDecl, FnItem, Ident, ImplBlock, InterfaceDecl, Str,
};
use crate::{Span, SyntaxKind, SyntaxNode, ast};
use ecow::EcoString;

node! {
    struct ModuleDecl
}

node! { struct UseDecl }
node! { struct UseTreeGroup }
node! { struct UseTreeLeaf }
node! { struct UseTreePath }

node! { struct ModuleContents }

impl<'a> ModuleContents<'a> {
    pub fn imports(self) -> impl DoubleEndedIterator<Item = UseDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
    pub fn functions(self) -> impl DoubleEndedIterator<Item = FnItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn classes(self) -> impl DoubleEndedIterator<Item = ClassDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn interfaces(self) -> impl DoubleEndedIterator<Item = InterfaceDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn implementations(self) -> impl DoubleEndedIterator<Item = ImplBlock<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn extensions(self) -> impl DoubleEndedIterator<Item = ExtensionDecl<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

/// A leaf in a grouped import, retaining real source spans for resolution.
#[derive(Clone, Debug)]
pub struct ImportPath {
    pub components: Vec<(EcoString, Span)>,
    pub alias: Option<(EcoString, Span)>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy)]
/// One node in a structured `use` declaration.
pub enum UseTree<'a> {
    Group(UseTreeGroup<'a>),
    Path(UseTreePath<'a>),
    Leaf(UseTreeLeaf<'a>),
}

impl<'a> AstNode<'a> for UseTree<'a> {
    fn from_untyped(node: &'a SyntaxNode) -> Option<Self> {
        match node.kind() {
            SyntaxKind::UseTreeGroup => UseTreeGroup::from_untyped(node).map(UseTree::Group),
            SyntaxKind::UseTreeLeaf => UseTreeLeaf::from_untyped(node).map(UseTree::Leaf),
            SyntaxKind::UseTreePath => UseTreePath::from_untyped(node).map(UseTree::Path),
            _ => None,
        }
    }

    fn to_untyped(&self) -> &'a SyntaxNode {
        match self {
            UseTree::Group(use_tree_group) => use_tree_group.to_untyped(),
            UseTree::Path(use_tree_path) => use_tree_path.to_untyped(),
            UseTree::Leaf(use_tree_leaf) => use_tree_leaf.to_untyped(),
        }
    }
}

impl<'a> UseTreeGroup<'a> {
    pub fn trees(self) -> impl DoubleEndedIterator<Item = UseTree<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

impl<'a> UseTreePath<'a> {
    pub fn name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn rest(self) -> Option<UseTree<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::ColonColon)
            .find_map(SyntaxNode::cast)
    }
}

impl<'a> UseTreeLeaf<'a> {
    pub fn name(self) -> Option<Ident<'a>> {
        // An alias must never stand in for a missing imported name.
        self.0
            .children()
            .find(|node| !node.kind().is_trivia())
            .and_then(SyntaxNode::cast)
    }

    pub fn alias(self) -> Option<Ident<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::AsKW)
            .find_map(SyntaxNode::cast)
    }
}

impl UseTree<'_> {
    fn collect_paths(self, prefix: &[(EcoString, Span)], paths: &mut Vec<ImportPath>) {
        match self {
            UseTree::Group(use_tree_group) => {
                for tree in use_tree_group.trees() {
                    tree.collect_paths(prefix, paths);
                }
            }
            UseTree::Path(use_tree_path) => {
                // Reject errors in this prefix, not errors in its child group:
                // complete siblings must remain available during editing.
                if use_tree_path
                    .0
                    .children()
                    .any(|node| node.cast::<UseTree>().is_none() && !node.errors().is_empty())
                {
                    return;
                }
                let (Some(name), Some(rest)) = (use_tree_path.name(), use_tree_path.rest()) else {
                    return;
                };
                let components = {
                    let mut c = prefix.to_vec();
                    c.push((name.get().clone(), name.span()));
                    c
                };

                rest.collect_paths(&components, paths);
            }
            UseTree::Leaf(use_tree_leaf) => {
                if !use_tree_leaf.0.errors().is_empty() {
                    return;
                }
                let Some(name) = use_tree_leaf.name() else {
                    return;
                };
                let alias = use_tree_leaf.alias();
                if alias.is_none()
                    && use_tree_leaf
                        .0
                        .children()
                        .any(|node| node.kind() == SyntaxKind::AsKW)
                {
                    return;
                }
                let components = {
                    let mut c = prefix.to_vec();
                    c.push((name.get().clone(), name.span()));
                    c
                };

                let alias = alias.map(|i| (i.get().clone(), i.span()));

                paths.push(ImportPath {
                    components,
                    alias,
                    span: self.span(),
                });
            }
        }
    }
}

impl UseDecl<'_> {
    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }

    pub fn paths(self) -> Vec<ImportPath> {
        let mut paths = Vec::new();
        for tree in self
            .0
            .children()
            .filter_map(SyntaxNode::cast::<UseTree<'_>>)
        {
            tree.collect_paths(&[], &mut paths);
        }
        paths
    }
}

impl<'a> ModuleDecl<'a> {
    /// Missing names remain absent during incomplete-code recovery.
    pub fn name(self) -> Option<Ident<'a>> {
        self.0.try_cast_first()
    }

    pub fn is_public(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::PubKW)
    }

    /// `None` denotes an external module declaration.
    pub fn body(self) -> Option<ModuleContents<'a>> {
        self.0.try_cast_first()
    }
}

node! {
    struct ModuleImport
}

impl<'a> ModuleImport<'a> {
    pub fn source(self) -> EcoString {
        self.0.cast_first::<Str>().get()
    }

    pub fn source_span(self) -> Span {
        self.0.cast_first::<Str>().span()
    }

    pub fn alias(self) -> Option<ast::Ident<'a>> {
        let mut children = self
            .0
            .children()
            .take_while(|n| n.kind() != SyntaxKind::Colon);
        while let Some(child) = children.next() {
            if child.kind() == SyntaxKind::AsKW {
                return children.find_map(SyntaxNode::cast);
            }
        }

        None
    }

    pub fn items(self) -> impl DoubleEndedIterator<Item = ImportItem<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! {
    struct ImportItem
}

impl<'a> ImportItem<'a> {
    pub fn path(self) -> Expr<'a> {
        self.0.cast_first()
    }

    pub fn alias(self) -> Option<Ident<'a>> {
        self.0
            .children()
            .skip_while(|n| n.kind() != SyntaxKind::AsKW)
            .find_map(SyntaxNode::cast)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;

    #[test]
    fn grouped_imports_preserve_paths_aliases_and_spans() {
        let source = crate::Source::from_string(
            "imports",
            "pub use root::{a::Item as Alias, b::{one, two},};",
        );
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl<'_>>)
            .unwrap();
        assert!(declaration.is_public());
        let paths = declaration.paths();
        assert_eq!(paths.len(), 3);
        let names: Vec<_> = paths
            .iter()
            .map(|path| {
                path.components
                    .iter()
                    .map(|(name, _)| name.as_str())
                    .collect::<Vec<_>>()
                    .join("::")
            })
            .collect();
        assert_eq!(names, ["root::a::Item", "root::b::one", "root::b::two"]);
        assert_eq!(paths[0].alias.as_ref().unwrap().0, "Alias");
        for path in paths {
            for (name, span) in path.components.into_iter().chain(path.alias) {
                assert_eq!(source.span_text(span), Some(name.as_str()));
            }
        }
    }

    #[test]
    fn empty_import_groups_do_not_import_the_prefix() {
        let source = crate::Source::from_string("imports", "use root::{};");
        assert!(source.root_node().errors().is_empty());
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl<'_>>)
            .unwrap();
        assert!(declaration.paths().is_empty());
    }

    #[test]
    fn unfinished_import_recovers_other_paths_and_later_items() {
        let source =
            crate::Source::from_string("imports", "use root::{good, bad::}; fn later() {}");
        assert!(!source.root_node().errors().is_empty());
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl<'_>>)
            .unwrap();
        let paths = declaration.paths();
        assert_eq!(paths.len(), 1);
        assert_eq!(paths[0].components.last().unwrap().0, "good");
        assert!(
            source
                .root_node()
                .children()
                .any(|node| node.kind() == SyntaxKind::FnItem)
        );
    }

    fn recovered_paths(text: &str) -> (crate::Source, Vec<String>) {
        let source = crate::Source::from_string("recovery", text);
        assert!(!source.root_node().errors().is_empty(), "{text}");
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl>)
            .unwrap();
        let paths = declaration.paths();
        for path in &paths {
            for (name, span) in path.components.iter().chain(path.alias.iter()) {
                assert!(!name.is_empty());
                assert!(!span.is_detached());
                assert_eq!(source.span_text(*span), Some(name.as_str()));
            }
        }
        let names = paths
            .iter()
            .map(|path| {
                path.components
                    .iter()
                    .map(|(name, _)| name.as_str())
                    .collect::<Vec<_>>()
                    .join("::")
            })
            .collect();
        (source, names)
    }

    #[test]
    fn malformed_import_leaves_preserve_complete_siblings() {
        for text in [
            "use root::{good, *, next}; fn later() {}",
            "use root::{good, bad::, next}; fn later() {}",
            "use root::{good, bad as , next}; fn later() {}",
            "use root::{good, as Alias, next}; fn later() {}",
            "use root::{good, , next}; fn later() {}",
            "use root::{good, bad as * junk, next}; fn later() {}",
            "use root::{good, * junk, next}; fn later() {}",
        ] {
            let (source, paths) = recovered_paths(text);
            assert_eq!(paths, ["root::good", "root::next"], "{text}");
            assert!(
                source
                    .root_node()
                    .children()
                    .any(|node| node.kind() == SyntaxKind::FnItem),
                "{text}"
            );
        }
        let (_, paths) = recovered_paths("use {*}; fn later() {}");
        assert!(paths.is_empty());
    }

    #[test]
    fn missing_import_comma_preserves_both_names() {
        let (_, paths) = recovered_paths("use root::{first second};");
        assert_eq!(paths, ["root::first", "root::second"]);
    }

    #[test]
    fn unfinished_import_groups_preserve_later_declarations() {
        for item in [
            "fn later() {}",
            "pub fn later() {}",
            "mod later;",
            "class Later {}",
            "interface Later {}",
            "use other::item;",
        ] {
            let (source, paths) = recovered_paths(&format!("use root::{{good,\n{item}"));
            assert_eq!(paths, ["root::good"], "{item}");
            let items: Vec<_> = source
                .root_node()
                .children()
                .filter(|node| {
                    matches!(
                        node.kind(),
                        SyntaxKind::FnItem
                            | SyntaxKind::ModuleDecl
                            | SyntaxKind::ClassDecl
                            | SyntaxKind::InterfaceDecl
                            | SyntaxKind::UseDecl
                    )
                })
                .collect();
            assert_eq!(items.len(), 2, "{:#?}", source.root_node());
        }
        let source = crate::Source::from_string(
            "recovery",
            "fn main() { use root::{good,\nlet later = 4; }",
        );
        assert!(!source.root_node().errors().is_empty());
        let item = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<ast::FnItem>)
            .unwrap();
        assert!(
            item.body()
                .to_untyped()
                .children()
                .any(|node| node.kind() == SyntaxKind::LetBinding)
        );
    }

    #[test]
    fn import_recovery_does_not_damage_following_function_header() {
        for prefix in [
            "use root::{good,",
            "use root::",
            "use root as",
            "use root::{bad as",
        ] {
            let source =
                crate::Source::from_string("recovery", format!("{prefix}\nfn later() {{}}"));
            assert!(!source.root_node().errors().is_empty());
            let item = source
                .root_node()
                .children()
                .find_map(SyntaxNode::cast::<ast::FnItem>)
                .unwrap();
            assert_eq!(item.name().as_str(), "later");
            assert!(
                item.to_untyped().errors().is_empty(),
                "{:#?}",
                source.root_node()
            );
        }
    }

    #[test]
    fn incomplete_tree_accessors_do_not_invent_names_or_panic() {
        for text in ["use ;", "use root::;", "use root as ;"] {
            let (source, paths) = recovered_paths(text);
            assert!(paths.is_empty());
            let declaration = source
                .root_node()
                .children()
                .find_map(SyntaxNode::cast::<UseDecl>)
                .unwrap();
            let tree = declaration
                .to_untyped()
                .children()
                .find_map(SyntaxNode::cast::<UseTree>)
                .unwrap();
            match tree {
                UseTree::Path(path) => {
                    assert_eq!(path.name().unwrap().as_str(), "root");
                    let Some(UseTree::Leaf(leaf)) = path.rest() else {
                        panic!("missing recovery leaf")
                    };
                    assert!(leaf.name().is_none());
                }
                UseTree::Leaf(leaf) if text == "use ;" => assert!(leaf.name().is_none()),
                UseTree::Leaf(leaf) => {
                    assert_eq!(leaf.name().unwrap().as_str(), "root");
                    assert!(leaf.alias().is_none());
                }
                UseTree::Group(_) => panic!("unexpected group"),
            }
        }
    }

    #[test]
    fn import_depth_limit_preserves_following_siblings() {
        let text = format!(
            "use root::{{{}bad, next}}; fn later() {{}}",
            "nested::".repeat(300)
        );
        let (source, paths) = recovered_paths(&text);
        assert_eq!(paths, ["root::next"]);
        assert!(
            source
                .root_node()
                .errors()
                .iter()
                .any(|error| error.message.contains("nesting exceeds"))
        );
        assert!(
            source
                .root_node()
                .children()
                .any(|node| node.kind() == SyntaxKind::FnItem)
        );
        let (_, paths) = recovered_paths(&format!(
            "use {}bad{}; fn later() {{}}",
            "{".repeat(300),
            "}".repeat(300)
        ));
        assert!(paths.is_empty());
    }

    #[test]
    fn grouped_tree_shape_and_multiline_imports_are_preserved() {
        let source = crate::Source::from_string("imports", "use foo::{\nbar as baz,\nqux,\n};");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl>)
            .unwrap();
        let tree = declaration
            .to_untyped()
            .children()
            .find_map(SyntaxNode::cast::<UseTree>)
            .unwrap();
        let UseTree::Path(path) = tree else {
            panic!("expected prefix path")
        };
        let Some(UseTree::Group(group)) = path.rest() else {
            panic!("expected group")
        };
        assert_eq!(group.trees().count(), 2);
        assert_eq!(declaration.paths().len(), 2);
    }

    #[test]
    fn wildcard_imports_are_not_supported() {
        let source = crate::Source::from_string("imports", "use root::*; fn later() {}");
        assert!(!source.root_node().errors().is_empty());
        let declaration = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<UseDecl<'_>>)
            .unwrap();
        assert!(declaration.paths().is_empty());
    }

    #[test]
    fn imports_can_appear_in_executable_blocks() {
        let source = crate::Source::from_string(
            "imports",
            "fn main() { use super::helper as local; local(); }",
        );
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
    }

    #[test]
    fn declared_modules() {
        let source = crate::Source::from_string("modules", "pub mod a; mod b { fn f() {} }");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node()
        );
        let modules: Vec<_> = source
            .root_node()
            .children()
            .filter_map(SyntaxNode::cast::<ModuleDecl<'_>>)
            .collect();
        assert_eq!(modules.len(), 2);
        assert_eq!(modules[0].name().unwrap().get(), "a");
        assert!(modules[0].is_public());
        assert!(modules[0].body().is_none());
        assert_eq!(modules[1].name().unwrap().get(), "b");
        assert!(modules[1].body().is_some());
    }

    #[test]
    fn missing_module_name_is_not_a_placeholder() {
        let source = crate::Source::from_string("modules", "mod ; fn main() {}");
        let module = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<ModuleDecl<'_>>)
            .unwrap();
        assert!(module.name().is_none());
        assert!(!source.root_node().errors().is_empty());
        assert!(
            source
                .root_node()
                .children()
                .any(|node| node.kind() == SyntaxKind::FnItem)
        );
    }

    #[test]
    fn simple_module_import() {
        assert_ast! {
            "import \"foo\"",
            module as ModuleImport {
                assert_eq!(module.source(), "foo");
                assert_eq!(module.alias(), None);
                assert_eq!(module.items().count(), 0);
            }
        }
    }

    #[test]
    fn module_with_alias() {
        assert_ast! {
            "import \"foo\" as bar",
            module as ModuleImport {
                assert_eq!(module.source(), "foo");
                assert_eq!(module.items().count(), 0);
                with alias: Ident = module.alias().unwrap() => {
                    assert_eq!(alias.get(), "bar");
                }
            }
        }
    }

    #[test]
    fn module_with_items() {
        assert_ast! {
            "import \"foo\" as bar { baz, quz as quux }",
            module as ModuleImport {
                assert_eq!(module.source(), "foo");
                module.items() => [
                    item as ImportItem {
                        with path: Ident = item.path() => {
                            assert_eq!(path.get(), "baz");
                        }
                        assert_eq!(item.alias(), None);
                    }
                    item as ImportItem {
                        with path: Ident = item.path() => {
                            assert_eq!(path.get(), "quz");
                        }
                        assert_eq!(item.alias().unwrap().get(), "quux");
                    }
                ]
            }
        }
    }
}
