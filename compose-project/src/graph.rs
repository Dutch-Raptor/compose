//! Module-graph construction from declarations and source snapshots.

use crate::{Project, SourceRevision, SourceStore};
use compose_syntax::ast::{AstNode, ModuleDecl};
use compose_syntax::{Source, Span, SyntaxKind, SyntaxNode};
use std::collections::HashSet;
use std::path::{Path, PathBuf};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct ModuleId(pub usize);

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

#[derive(Clone, Debug)]
pub struct ProjectDiagnostic {
    pub span: Span,
    pub message: String,
}

/// A graph for one invocation. Source snapshots may be shared with other graphs.
#[derive(Clone, Debug)]
pub struct ModuleGraph {
    pub modules: Vec<ModuleNode>,
    pub diagnostics: Vec<ProjectDiagnostic>,
    /// Includes missing/competing lookup alternatives for file-watcher invalidation.
    pub lookup_paths: HashSet<PathBuf>,
    pub source_revision: SourceRevision,
}

impl ModuleGraph {
    pub fn build(
        project: &Project,
        sources: &mut SourceStore,
        entry: &Path,
    ) -> std::io::Result<Self> {
        let entry = project.checked_path(entry)?;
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
            ModuleId(0),
            snapshot.source.root_node(),
            &mut vec![entry],
        );
        graph.source_revision = sources.revision();
        Ok(graph)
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
            let Some(name) = declaration.name().map(|name| name.get().to_string()) else {
                continue;
            };
            if !names.insert(name.clone()) {
                self.error(node.span(), format!("duplicate module `{name}`"));
                continue;
            }
            let directory = self.modules[parent.0].directory.join(&name);
            if let Some(inline) = declaration.body() {
                let source = self.modules[parent.0].source.clone();
                let revision = self.modules[parent.0].revision;
                let id = self.push(
                    parent,
                    name,
                    declaration.is_public(),
                    source,
                    revision,
                    inline.to_untyped(),
                    directory,
                );
                self.visit(project, sources, id, inline.to_untyped(), files);
                continue;
            }
            let candidates = [directory.with_extension("cmps"), directory.join("mod.cmps")];
            let mut found = Vec::new();
            let mut failed = false;
            for candidate in candidates {
                self.lookup_paths.insert(candidate.clone());
                match project.checked_path(&candidate).and_then(|path| {
                    if sources.contains(&path)? {
                        Ok(Some(path))
                    } else {
                        Ok(None)
                    }
                }) {
                    Ok(Some(path)) => found.push(path),
                    Ok(None) => {}
                    Err(error) => {
                        self.error(node.span(), error.to_string());
                        failed = true;
                    }
                }
            }
            if failed {
                continue;
            }
            if found.len() != 1 {
                self.error(
                    node.span(),
                    if found.is_empty() {
                        format!(
                            "module `{name}` not found: expected {}.cmps or {}/mod.cmps",
                            directory.display(),
                            directory.display()
                        )
                    } else {
                        format!("competing file definitions for module `{name}`")
                    },
                );
                continue;
            }
            let path = &found[0];
            self.lookup_paths.insert(path.clone());
            if files.contains(path) {
                self.error(node.span(), "recursive external module source");
                continue;
            }
            match sources.load(path) {
                Ok(snapshot) => {
                    let id = self.push(
                        parent,
                        name,
                        declaration.is_public(),
                        snapshot.source.clone(),
                        snapshot.revision,
                        snapshot.source.root_node(),
                        directory,
                    );
                    files.push(path.clone());
                    self.visit(project, sources, id, snapshot.source.root_node(), files);
                    files.pop();
                }
                Err(error) => self.error(node.span(), error.to_string()),
            }
        }
    }

    fn depth(&self, mut id: ModuleId) -> usize {
        let mut depth = 0;
        while let Some(parent) = self.modules[id.0].parent {
            depth += 1;
            id = parent;
        }
        depth
    }

    /// Include missing alternatives as well as canonical source identities.
    /// Callers can invalidate only dependent graphs on filesystem/overlay events.
    pub fn is_affected_by(&self, path: &Path) -> std::io::Result<bool> {
        let lexical = crate::lexical_path(path)?;
        let canonical = crate::identity(path)?;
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

    #[allow(
        clippy::too_many_arguments,
        reason = "each argument is one required field of the module node being inserted"
    )]
    fn push(
        &mut self,
        parent: ModuleId,
        name: String,
        public: bool,
        source: Source,
        revision: SourceRevision,
        body: &SyntaxNode,
        directory: PathBuf,
    ) -> ModuleId {
        let id = ModuleId(self.modules.len());
        self.modules.push(ModuleNode {
            parent: Some(parent),
            name,
            public,
            source,
            revision,
            body: body.span(),
            directory,
            children: Vec::new(),
        });
        self.modules[parent.0].children.push(id);
        id
    }
}
