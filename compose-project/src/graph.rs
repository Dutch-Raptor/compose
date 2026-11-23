//! Module-graph construction from declarations and source snapshots.

use crate::{Project, SourceRevision, SourceStore};
use compose_syntax::ast::{AstNode, ModuleDecl};
use compose_syntax::{Source, Span, SyntaxKind, SyntaxNode, Vfs};
use std::collections::HashSet;
use std::ops::Index;
use std::path::{Path, PathBuf};

compose_utils::define_dense_id! {
    /// Dense identity of a module in one [`ModuleGraph`].
    pub struct ModuleId;
}

#[derive(Clone, Debug)]
pub struct ModuleNode {
    pub parent: Option<ModuleId>,
    pub name: String,
    pub public: bool,
    pub source: Source,
    pub revision: SourceRevision,
    /// A module's code body, not the surrounding declaration/function scope.
    pub body: Span,
    pub directory: PathBuf,
    pub children: Vec<ModuleId>,
}

impl ModuleNode {
    /// Recover the exact body from its immutable source snapshot. Inline modules
    /// do not use their surrounding file's root as their declaration scope.
    ///
    /// # Panics
    ///
    /// Panics if the graph node does not refer to a node in its source snapshot.
    #[must_use]
    pub fn body_node(&self) -> &SyntaxNode {
        fn find(node: &SyntaxNode, span: Span) -> Option<&SyntaxNode> {
            if node.span() == span {
                return Some(node);
            }
            node.children().find_map(|child| find(child, span))
        }
        find(self.source.root_node(), self.body)
            .expect("module body belongs to its source snapshot")
    }
}

struct PendingModule {
    name: String,
    public: bool,
    source: Source,
    revision: SourceRevision,
    body: Span,
    directory: PathBuf,
}

struct ExternalModule {
    parent: ModuleId,
    declaration: Span,
    public: bool,
    name: String,
    directory: PathBuf,
    path: PathBuf,
}

#[derive(Clone, Debug)]
pub struct ProjectDiagnostic {
    pub span: Span,
    pub message: String,
}

/// A graph for one invocation. Source snapshots may be shared with other graphs.
#[derive(Clone, Debug)]
pub struct ModuleGraph {
    modules: Vec<ModuleNode>,
    pub diagnostics: Vec<ProjectDiagnostic>,
    /// Includes missing/competing lookup alternatives for file-watcher invalidation.
    pub lookup_paths: HashSet<PathBuf>,
    pub source_revision: SourceRevision,
}

impl ModuleGraph {
    /// Returns the identity of the root module.
    #[must_use]
    pub fn root_id(&self) -> ModuleId {
        ModuleId::from_index(0)
    }

    /// Returns the root module.
    #[must_use]
    pub fn root(&self) -> &ModuleNode {
        &self[self.root_id()]
    }

    /// Returns the number of modules in the graph.
    #[must_use]
    pub const fn len(&self) -> usize {
        self.modules.len()
    }

    /// Returns whether the graph contains no modules.
    ///
    /// Graphs produced by [`Self::build`] always contain a root module.
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.modules.is_empty()
    }

    /// Iterates over module identities and nodes in declaration order.
    #[must_use]
    pub fn modules(&self) -> impl ExactSizeIterator<Item = (ModuleId, &ModuleNode)> {
        self.modules
            .iter()
            .enumerate()
            .map(|(index, module)| (ModuleId::from_index(index), module))
    }

    /// Builds the declared module graph rooted at `entry`.
    ///
    /// # Errors
    ///
    /// Returns an error when the entry cannot be confined to the project or
    /// its source cannot be loaded. Errors in child declarations are retained
    /// as graph diagnostics instead.
    pub fn build(
        project: &Project,
        sources: &mut SourceStore,
        entry: &Path,
    ) -> std::io::Result<Self> {
        let entry = project.checked_path(sources.files(), entry)?;
        let snapshot = sources.load(&entry)?;
        let mut graph = Self {
            modules: vec![ModuleNode {
                parent: None,
                name: "root".into(),
                public: true,
                body: snapshot.source.root_node().span(),
                source: snapshot.source.clone(),
                revision: snapshot.revision,
                directory: entry
                    .parent()
                    .ok_or_else(|| std::io::Error::other("entry has no parent"))?
                    .into(),
                children: Vec::new(),
            }],
            diagnostics: Vec::new(),
            lookup_paths: HashSet::from([entry.clone()]),
            source_revision: SourceRevision::default(),
        };
        graph.visit(
            project,
            sources,
            graph.root_id(),
            snapshot.source.root_node(),
            &mut vec![entry],
        );
        graph.source_revision = sources.revision();
        Ok(graph)
    }

    /// Builds a graph whose only module is the root of `source`.
    ///
    /// Module declarations in `source` are not followed, so the graph has no child modules and
    /// no lookup paths. The root module has no directory, because nothing is loaded relative to
    /// it.
    #[must_use]
    pub fn standalone(source: Source) -> Self {
        Self {
            modules: vec![ModuleNode {
                parent: None,
                name: "root".into(),
                public: true,
                body: source.root_node().span(),
                source,
                revision: SourceRevision::default(),
                directory: PathBuf::new(),
                children: Vec::new(),
            }],
            diagnostics: Vec::new(),
            lookup_paths: HashSet::new(),
            source_revision: SourceRevision::default(),
        }
    }

    fn error(&mut self, span: Span, message: impl Into<String>) {
        self.diagnostics.push(ProjectDiagnostic {
            span,
            message: message.into(),
        });
    }

    fn visit(
        &mut self,
        project: &Project,
        sources: &mut SourceStore,
        parent: ModuleId,
        body: &SyntaxNode,
        files: &mut Vec<PathBuf>,
    ) {
        if files.len() > 256 || self.depth(parent) > 256 {
            self.error(body.span(), "module nesting exceeds 256 levels");
            return;
        }
        let mut names = HashSet::new();
        for node in body.children() {
            let Some(declaration) = node.cast::<ModuleDecl<'_>>() else {
                if node.cast::<compose_syntax::ast::Statement<'_>>().is_some() {
                    self.error(node.span(), "module bodies contain items only; executable statements and expressions belong inside functions/methods");
                }
                self.check_nested_mod(node);
                continue;
            };
            self.visit_declaration(project, sources, parent, declaration, &mut names, files);
        }
    }

    fn visit_declaration(
        &mut self,
        project: &Project,
        sources: &mut SourceStore,
        parent: ModuleId,
        declaration: ModuleDecl<'_>,
        names: &mut HashSet<String>,
        files: &mut Vec<PathBuf>,
    ) {
        let Some(name) = declaration.name().map(|name| name.get().to_string()) else {
            return;
        };
        if !names.insert(name.clone()) {
            self.error(declaration.span(), format!("duplicate module `{name}`"));
            return;
        }

        let directory = self[parent].directory.join(&name);
        if let Some(body) = declaration.body() {
            let id = self.insert(
                parent,
                PendingModule {
                    name,
                    public: declaration.is_public(),
                    source: self[parent].source.clone(),
                    revision: self[parent].revision,
                    body: body.span(),
                    directory,
                },
            );
            self.visit(project, sources, id, body.to_untyped(), files);
            return;
        }

        let Some(path) =
            self.find_external_module(project, sources, declaration.span(), &name, &directory)
        else {
            return;
        };
        if files.contains(&path) {
            self.error(declaration.span(), "recursive external module source");
            return;
        }
        self.visit_external_module(
            project,
            sources,
            ExternalModule {
                parent,
                declaration: declaration.span(),
                public: declaration.is_public(),
                name,
                directory,
                path,
            },
            files,
        );
    }

    fn find_external_module(
        &mut self,
        project: &Project,
        sources: &SourceStore,
        declaration: Span,
        name: &str,
        directory: &Path,
    ) -> Option<PathBuf> {
        let candidates = [directory.with_extension("cmps"), directory.join("mod.cmps")];
        let mut found = Vec::new();
        for candidate in candidates {
            self.lookup_paths.insert(candidate.clone());
            match project
                .checked_path(sources.files(), &candidate)
                .and_then(|path| sources.contains(&path).map(|exists| exists.then_some(path)))
            {
                Ok(Some(path)) => found.push(path),
                Ok(None) => {}
                Err(error) => {
                    self.error(declaration, error.to_string());
                    return None;
                }
            }
        }

        match found.as_slice() {
            [path] => Some(path.clone()),
            [] => {
                self.error(
                    declaration,
                    format!(
                        "module `{name}` not found: expected {}.cmps or {}/mod.cmps",
                        directory.display(),
                        directory.display()
                    ),
                );
                None
            }
            _ => {
                self.error(
                    declaration,
                    format!("competing file definitions for module `{name}`"),
                );
                None
            }
        }
    }

    fn visit_external_module(
        &mut self,
        project: &Project,
        sources: &mut SourceStore,
        module: ExternalModule,
        files: &mut Vec<PathBuf>,
    ) {
        match sources.load(&module.path) {
            Ok(snapshot) => {
                let id = self.insert(
                    module.parent,
                    PendingModule {
                        name: module.name,
                        public: module.public,
                        body: snapshot.source.root_node().span(),
                        source: snapshot.source.clone(),
                        revision: snapshot.revision,
                        directory: module.directory,
                    },
                );
                files.push(module.path);
                self.visit(project, sources, id, snapshot.source.root_node(), files);
                files.pop();
            }
            Err(error) => self.error(module.declaration, error.to_string()),
        }
    }

    fn depth(&self, mut id: ModuleId) -> usize {
        let mut depth = 0;
        while let Some(parent) = self[id].parent {
            depth += 1;
            id = parent;
        }
        depth
    }

    /// Include missing alternatives as well as canonical source identities.
    /// Callers can invalidate only dependent graphs on filesystem/overlay events.
    ///
    /// # Errors
    ///
    /// Returns an error when the path or one of its existing ancestors cannot
    /// be resolved to a stable identity.
    pub fn is_affected_by(&self, files: &dyn Vfs, path: &Path) -> std::io::Result<bool> {
        let lexical = crate::lexical_path(path);
        let canonical = files.canonical(path)?;
        Ok(self.lookup_paths.contains(&lexical) || self.lookup_paths.contains(&canonical))
    }

    fn check_nested_mod(&mut self, node: &SyntaxNode) {
        if node.kind() == SyntaxKind::ModuleDecl {
            self.error(
                node.span(),
                "`mod` declarations are allowed only at module level",
            );
        } else {
            for child in node.children() {
                self.check_nested_mod(child);
            }
        }
    }

    fn insert(&mut self, parent: ModuleId, module: PendingModule) -> ModuleId {
        let id = ModuleId::from_index(self.modules.len());
        self.modules.push(ModuleNode {
            parent: Some(parent),
            name: module.name,
            public: module.public,
            source: module.source,
            revision: module.revision,
            body: module.body,
            directory: module.directory,
            children: Vec::new(),
        });
        self.modules[parent.index()].children.push(id);
        id
    }
}

impl Index<ModuleId> for ModuleGraph {
    type Output = ModuleNode;

    fn index(&self, id: ModuleId) -> &Self::Output {
        &self.modules[id.index()]
    }
}
