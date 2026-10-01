//! Declaration-first module linking. Bindings are routes to declarations, not
//! copies of declarations; aliases never create new nominal/callable identities.
use crate::scope::ScopeSource;
use crate::symbol::{SymbolKind, SymbolOrigin};
use crate::{NameResolver, ProgramResolution, ResolutionResult, Symbol, SymbolUsage};
use compose_project::{ModuleGraph, ModuleId, ProjectDiagnostic};
use compose_syntax::ast::{
    AstNode, ClassDecl, FnItem, ImportPath, InterfaceDecl, ModuleDecl, UseDecl,
};
use compose_syntax::{Span, SyntaxKind, SyntaxNode};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct DeclarationId(pub usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DeclarationKind {
    Module(ModuleId),
    Function,
    Class,
    Interface,
}

#[derive(Clone, Debug)]
pub struct Declaration {
    pub name: String,
    pub home: ModuleId,
    pub public: bool,
    pub kind: DeclarationKind,
    pub span: Span,
    pub name_span: Span,
}

#[derive(Clone, Debug)]
pub struct ImportBinding {
    pub declaration: DeclarationId,
    /// The module owning this route, independent of the declaration's home.
    pub home: ModuleId,
    pub public: bool,
    pub span: Span,
}

#[derive(Clone, Debug)]
pub struct LinkedModule {
    pub parent: Option<ModuleId>,
    pub path: String,
    pub bindings: BTreeMap<String, ImportBinding>,
    pub ambiguous: BTreeSet<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PathError {
    Empty,
    Missing { module: ModuleId, name: String },
    Private { module: ModuleId, name: String },
    Ambiguous { module: ModuleId, name: String },
    NotModule { name: String },
    NoParent,
}

impl std::fmt::Display for PathError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Empty => write!(f, "empty import path"),
            Self::Missing { name, .. } => write!(f, "unresolved import `{name}`"),
            Self::Private { name, .. } => write!(
                f,
                "`{name}` is private to its defining module and descendants"
            ),
            Self::Ambiguous { name, .. } => write!(f, "ambiguous declaration/import `{name}`"),
            Self::NotModule { name } => write!(f, "`{name}` is not a module"),
            Self::NoParent => write!(f, "`super` cannot escape the root module"),
        }
    }
}

impl std::error::Error for PathError {}

impl NameResolver<'_, '_> {
    pub(crate) fn bind_linked_ident(
        &mut self,
        name: compose_syntax::ast::Ident<'_>,
        symbol: crate::SymbolId,
    ) {
        if matches!(
            self.frames.current().source(),
            ScopeSource::ModuleRoot { .. }
        ) && self.program.as_ref().is_some_and(|program| {
            program.index.modules[self.graph_module.unwrap().0]
                .ambiguous
                .contains(name.as_str())
        }) {
            return;
        }
        self.frames.bind_lexical(name.get().clone(), symbol);
    }
    /// Resolve one declared tree against pre-collected declaration identities.
    /// All graph sources must already be indexed in the resolver's ExprIdTable.
    pub fn resolve_program(&mut self, graph: &ModuleGraph) -> ResolutionResult {
        let index = ProgramIndex::link(graph);
        for diagnostic in &index.diagnostics {
            self.sink.error(compose_library::SourceDiagnostic::error(
                diagnostic.span,
                diagnostic.message.clone(),
            ));
        }
        self.modules[1].name = "root".into();
        for module in index.modules.iter().skip(1) {
            self.modules.push(crate::module::Module {
                name: module.path.clone().into(),
                id: self.module_ids.next(),
            });
        }
        let mut symbols = Vec::new();
        for (position, declaration) in index.declarations.iter().enumerate() {
            let id = self.symbol_ids.next();
            let origin = if position == 0 {
                SymbolOrigin::Implicit
            } else {
                SymbolOrigin::Static(self.expr_id(declaration.name_span))
            };
            let mut symbol = Symbol::new(
                declaration.name.clone().into(),
                id,
                self.modules[declaration.home.0 + 1].id,
                origin,
            );
            symbol.with_kind(match declaration.kind {
                DeclarationKind::Module(_) => SymbolKind::Module,
                DeclarationKind::Function => SymbolKind::Function,
                DeclarationKind::Class | DeclarationKind::Interface => SymbolKind::Type,
            });
            self.symbol_table.insert(symbol);
            if position != 0 {
                self.expr_to_symbol
                    .insert(self.expr_id(declaration.name_span), id);
            }
            symbols.push(id);
        }
        self.program = Some(ProgramResolution { index, symbols });
        for (position, module) in graph.modules.iter().enumerate() {
            self.graph_module = Some(ModuleId(position));
            self.current_module_idx = position + 1;
            self.frames.enter_frame(
                self.scope_ids.next(),
                ScopeSource::module(self.current_module_id()),
            );
            let body = module.body_node();
            self.resolve_code(
                body.children().filter_map(SyntaxNode::cast).collect(),
                body.children().filter_map(SyntaxNode::cast).collect(),
                body.children().filter_map(SyntaxNode::cast).collect(),
                body.children().filter_map(SyntaxNode::cast).collect(),
                body.children().filter_map(SyntaxNode::cast).collect(),
                body.children().filter_map(SyntaxNode::cast).collect(),
            );
            self.frames.exit_frame();
        }
        ResolutionResult {
            program: self.program.clone(),
            modules: self.modules.clone(),
            symbol_table: self.symbol_table.clone(),
            sink: self.sink.clone(),
            usages: self.symbol_usage.clone(),
            unresolved_symbols: self.unresolved_symbols.clone(),
            scopes: self.frames.to_scopes(),
            expr_to_symbol: self.expr_to_symbol.clone(),
            lambda_captures: self.lambda_captures.clone(),
        }
    }

    fn source_path(&self, components: &[&str]) -> Result<DeclarationId, PathError> {
        let program = self
            .program
            .as_ref()
            .expect("program path query requires program resolution");
        let module = self.graph_module.expect("program module is current");
        let Some((head, tail)) = components.split_first() else {
            return Err(PathError::Empty);
        };
        if !matches!(*head, "root" | "self" | "super") {
            if let Some(symbol) = self.get(head) {
                let declaration = program
                    .symbols
                    .iter()
                    .position(|candidate| *candidate == symbol)
                    .map(DeclarationId)
                    .ok_or_else(|| PathError::NotModule {
                        name: (*head).into(),
                    })?;
                return program.index.resolve_from(module, declaration, tail);
            }
        }
        program.index.resolve_path(module, components)
    }

    pub(crate) fn resolve_imports(&mut self, imports: &[UseDecl<'_>]) {
        if self.program.is_none() {
            return;
        }
        let mut pending: Vec<_> = imports.iter().flat_map(|import| import.paths()).collect();
        loop {
            let before = pending.len();
            let mut deferred = Vec::new();
            for path in pending {
                let components: Vec<_> = path
                    .components
                    .iter()
                    .map(|(name, _)| name.as_str())
                    .collect();
                match self.source_path(&components) {
                    Ok(declaration) => {
                        let symbol = self.program.as_ref().unwrap().symbols[declaration.0];
                        let (name, span) = path
                            .alias
                            .as_ref()
                            .or_else(|| path.components.last())
                            .expect("nonempty import leaf");
                        if matches!(
                            self.frames.current().source(),
                            ScopeSource::ModuleRoot { .. }
                        ) && self.program.as_ref().unwrap().index.modules
                            [self.graph_module.unwrap().0]
                            .ambiguous
                            .contains(name.as_str())
                        {
                            continue;
                        }
                        if self
                            .frames
                            .current()
                            .get(name)
                            .is_some_and(|existing| existing != symbol)
                        {
                            self.sink.error(compose_library::SourceDiagnostic::error(
                                *span,
                                format!("conflicting import binding `{name}`"),
                            ));
                            continue;
                        }
                        self.frames.bind_lexical(name.clone(), symbol);
                        self.expr_to_symbol.insert(self.expr_id(*span), symbol);
                        self.expr_to_symbol.insert(self.expr_id(path.span), symbol);
                    }
                    Err(PathError::Missing { .. }) => deferred.push(path),
                    Err(error) => self.sink.error(compose_library::SourceDiagnostic::error(
                        path.span,
                        error.to_string(),
                    )),
                }
            }
            if deferred.is_empty() {
                break;
            }
            if deferred.len() == before {
                for path in deferred {
                    self.sink.error(compose_library::SourceDiagnostic::error(
                        path.span,
                        "unresolved block import or alias cycle",
                    ));
                }
                break;
            }
            pending = deferred;
        }
    }

    pub(crate) fn resolve_type_path(&mut self, names: &[compose_syntax::ast::Ident<'_>]) {
        let components: Vec<_> = names.iter().map(|name| name.as_str()).collect();
        match self.source_path(&components) {
            Ok(declaration) => {
                let symbol = self.program.as_ref().unwrap().symbols[declaration.0];
                let name = names.last().expect("nonempty type path");
                let expr_id = self.expr_id(name.span());
                self.expr_to_symbol.insert(expr_id, symbol);
                self.symbol_usage.push(SymbolUsage {
                    symbol_id: symbol,
                    expr_id,
                });
                if self.symbol(symbol).symbol_kind != SymbolKind::Type {
                    self.sink.error(compose_library::SourceDiagnostic::error(
                        name.span(),
                        "expected a type in qualified annotation",
                    ));
                }
            }
            Err(error) => self.sink.error(compose_library::SourceDiagnostic::error(
                names.last().unwrap().span(),
                error.to_string(),
            )),
        }
    }

    pub(crate) fn resolve_module_member(&mut self, path: compose_syntax::ast::PathAccess<'_>) {
        let Some(program) = &self.program else { return };
        let Some(target) = self.expr_to_symbol.get(&self.expr_id(path.target().span())) else {
            return;
        };
        let Some(declaration) = program.symbols.iter().position(|symbol| symbol == target) else {
            return;
        };
        let DeclarationKind::Module(_) = program.index.declarations[declaration].kind else {
            return;
        };
        let module = self.graph_module.unwrap();
        match program.index.resolve_from(
            module,
            DeclarationId(declaration),
            &[path.member().as_str()],
        ) {
            Ok(declaration) => {
                let symbol = program.symbols[declaration.0];
                self.expr_to_symbol
                    .insert(self.expr_id(path.span()), symbol);
                let expr_id = self.expr_id(path.member().span());
                self.expr_to_symbol.insert(expr_id, symbol);
                self.symbol_usage.push(SymbolUsage {
                    symbol_id: symbol,
                    expr_id,
                });
            }
            Err(error) => self.sink.error(compose_library::SourceDiagnostic::error(
                path.member().span(),
                error.to_string(),
            )),
        }
    }

    pub(crate) fn resolve_namespace_root(&mut self, target: compose_syntax::ast::Expr<'_>) -> bool {
        let compose_syntax::ast::Expr::Ident(name) = target else {
            return false;
        };
        if !matches!(name.as_str(), "root" | "self" | "super") || self.program.is_none() {
            return false;
        }
        match self
            .program
            .as_ref()
            .unwrap()
            .index
            .resolve_path(self.graph_module.unwrap(), &[name.as_str()])
        {
            Ok(declaration) => {
                let symbol = self.program.as_ref().unwrap().symbols[declaration.0];
                let expr_id = self.expr_id(name.span());
                self.expr_to_symbol.insert(expr_id, symbol);
                self.symbol_usage.push(SymbolUsage {
                    symbol_id: symbol,
                    expr_id,
                });
            }
            Err(error) => self.sink.error(compose_library::SourceDiagnostic::error(
                name.span(),
                error.to_string(),
            )),
        }
        true
    }
}

/// Immutable after linking. The checker/resolver may attach symbols to these
/// declaration identities, while the editor uses the same access/path queries.
#[derive(Clone, Debug)]
pub struct ProgramIndex {
    pub modules: Vec<LinkedModule>,
    pub declarations: Vec<Declaration>,
    pub diagnostics: Vec<ProjectDiagnostic>,
    module_declarations: Vec<DeclarationId>,
    pub imports: BTreeMap<Span, DeclarationId>,
}

struct PendingImport {
    home: ModuleId,
    public: bool,
    path: ImportPath,
    span: Span,
}

impl ProgramIndex {
    pub fn link(graph: &ModuleGraph) -> Self {
        let mut index = Self {
            modules: Vec::new(),
            declarations: Vec::new(),
            diagnostics: graph.diagnostics.clone(),
            module_declarations: Vec::new(),
            imports: BTreeMap::new(),
        };
        // Allocate every module before importing anything; references may point
        // forward or participate in legitimate mutual recursion.
        for (position, module) in graph.modules.iter().enumerate() {
            let id = ModuleId(position);
            let path = module.parent.map_or_else(
                || "root".into(),
                |parent| format!("{}::{}", index.modules[parent.0].path, module.name),
            );
            index.modules.push(LinkedModule {
                parent: module.parent,
                path,
                bindings: BTreeMap::new(),
                ambiguous: BTreeSet::new(),
            });
            let naming = module.parent.and_then(|parent| {
                graph.modules[parent.0]
                    .body_node()
                    .children()
                    .filter_map(SyntaxNode::cast::<ModuleDecl<'_>>)
                    .find(|item| item.name().is_some_and(|name| name.as_str() == module.name))
            });
            let declaration = Declaration {
                name: module.name.clone(),
                home: module.parent.unwrap_or(id),
                public: module.public,
                kind: DeclarationKind::Module(id),
                span: naming.map_or(module.body, |item| item.span()),
                name_span: naming
                    .and_then(ModuleDecl::name)
                    .map_or(module.body, |name| name.span()),
            };
            let declaration_id = DeclarationId(index.declarations.len());
            index.declarations.push(declaration);
            index.module_declarations.push(declaration_id);
        }
        let mut pending = Vec::new();
        for (position, module) in graph.modules.iter().enumerate() {
            let home = ModuleId(position);
            for child in &module.children {
                let id = index.module_declarations[child.0];
                let declaration = &index.declarations[id.0];
                index.insert(
                    home,
                    declaration.name.clone(),
                    ImportBinding {
                        declaration: id,
                        home,
                        public: declaration.public,
                        span: declaration.name_span,
                    },
                );
            }
            for node in module.body_node().children() {
                let item = if let Some(item) = node.cast::<FnItem<'_>>() {
                    item.try_name()
                        .map(|name| (name, item.is_public(), DeclarationKind::Function))
                } else if let Some(item) = node.cast::<ClassDecl<'_>>() {
                    item.try_name()
                        .map(|name| (name, item.is_public(), DeclarationKind::Class))
                } else if let Some(item) = node.cast::<InterfaceDecl<'_>>() {
                    item.try_name()
                        .map(|name| (name, item.is_public(), DeclarationKind::Interface))
                } else {
                    None
                };
                if let Some((name, public, kind)) = item {
                    let id = DeclarationId(index.declarations.len());
                    index.declarations.push(Declaration {
                        name: name.as_str().into(),
                        home,
                        public,
                        kind,
                        span: node.span(),
                        name_span: name.span(),
                    });
                    index.insert(
                        home,
                        name.as_str().into(),
                        ImportBinding {
                            declaration: id,
                            home,
                            public,
                            span: name.span(),
                        },
                    );
                }
                if let Some(import) = node.cast::<UseDecl<'_>>() {
                    for path in import.paths() {
                        pending.push(PendingImport {
                            home,
                            public: import.is_public(),
                            path,
                            span: import.span(),
                        });
                    }
                } else if node.kind() != SyntaxKind::ModuleDecl {
                    index.reject_nested_public_use(node);
                }
            }
        }
        // A bounded fixed point resolves aliases/re-exports before any body.
        // Successful imports leave the frontier permanently, guaranteeing termination.
        loop {
            let before = pending.len();
            let mut deferred = Vec::new();
            for import in pending {
                let components: Vec<_> = import
                    .path
                    .components
                    .iter()
                    .map(|(name, _)| name.as_str())
                    .collect();
                match index.resolve_path(import.home, &components) {
                    Ok(declaration) => {
                        let target = &index.declarations[declaration.0];
                        if import.public && !target.public {
                            index.error(
                                import.span,
                                "`pub use` cannot widen a private declaration's visibility",
                            );
                            continue;
                        }
                        let (name, span) = import.path.alias.as_ref().map_or_else(
                            || {
                                let (name, span) =
                                    import.path.components.last().expect("nonempty import leaf");
                                (name.to_string(), *span)
                            },
                            |(name, span)| (name.to_string(), *span),
                        );
                        index.insert(
                            import.home,
                            name,
                            ImportBinding {
                                declaration,
                                home: import.home,
                                public: import.public,
                                span,
                            },
                        );
                        index.imports.insert(import.path.span, declaration);
                        if let Some((_, span)) = import.path.alias {
                            index.imports.insert(span, declaration);
                        }
                    }
                    Err(PathError::Missing { .. }) => deferred.push(import),
                    Err(error) => index.error(import.span, error.to_string()),
                }
            }
            if deferred.is_empty() {
                break;
            }
            if deferred.len() == before {
                for import in deferred {
                    let components: Vec<_> = import
                        .path
                        .components
                        .iter()
                        .map(|(name, _)| name.as_str())
                        .collect();
                    let message = index
                        .resolve_path(import.home, &components)
                        .expect_err("unresolved import frontier")
                        .to_string();
                    index.error(import.span, format!("{message}; import/alias/re-export chains must reach a declaration (cycles are not allowed)"));
                }
                break;
            }
            pending = deferred;
        }
        index
    }

    fn error(&mut self, span: Span, message: impl Into<String>) {
        self.diagnostics.push(ProjectDiagnostic {
            span,
            message: message.into(),
        });
    }

    fn insert(&mut self, home: ModuleId, name: String, binding: ImportBinding) {
        if self.modules[home.0].ambiguous.contains(&name) {
            self.error(
                binding.span,
                format!("conflicting declarations/imports for `{name}`"),
            );
            return;
        }
        if let Some(existing) = self.modules[home.0].bindings.get_mut(&name) {
            if existing.declaration == binding.declaration {
                existing.public |= binding.public;
            } else {
                self.modules[home.0].bindings.remove(&name);
                self.modules[home.0].ambiguous.insert(name.clone());
                self.error(
                    binding.span,
                    format!("conflicting declarations/imports for `{name}`"),
                );
            }
        } else {
            self.modules[home.0].bindings.insert(name, binding);
        }
    }

    fn reject_nested_public_use(&mut self, node: &SyntaxNode) {
        if let Some(import) = node.cast::<UseDecl<'_>>()
            && import.is_public()
        {
            self.error(node.span(), "`pub use` is allowed only at module level");
        }
        for child in node.children() {
            self.reject_nested_public_use(child);
        }
    }

    pub fn is_descendant(&self, mut module: ModuleId, ancestor: ModuleId) -> bool {
        loop {
            if module == ancestor {
                return true;
            }
            let Some(parent) = self.modules[module.0].parent else {
                return false;
            };
            module = parent;
        }
    }

    pub fn accessible(&self, from: ModuleId, binding: &ImportBinding) -> bool {
        binding.public || self.is_descendant(from, binding.home)
    }

    pub fn member(
        &self,
        from: ModuleId,
        owner: ModuleId,
        name: &str,
    ) -> Result<DeclarationId, PathError> {
        if self.modules[owner.0].ambiguous.contains(name) {
            return Err(PathError::Ambiguous {
                module: owner,
                name: name.into(),
            });
        }
        let binding =
            self.modules[owner.0]
                .bindings
                .get(name)
                .ok_or_else(|| PathError::Missing {
                    module: owner,
                    name: name.into(),
                })?;
        if !self.accessible(from, binding) {
            return Err(PathError::Private {
                module: owner,
                name: name.into(),
            });
        }
        Ok(binding.declaration)
    }

    /// Resolve a source path, checking every segment. Re-export routes therefore
    /// work through private modules without making those modules public.
    pub fn resolve_path(
        &self,
        from: ModuleId,
        components: &[&str],
    ) -> Result<DeclarationId, PathError> {
        let Some((head, tail)) = components.split_first() else {
            return Err(PathError::Empty);
        };
        let target = match *head {
            "root" => self.module_declarations[0],
            "self" => self.module_declarations[from.0],
            "super" => {
                self.module_declarations[self.modules[from.0].parent.ok_or(PathError::NoParent)?.0]
            }
            name => self.member(from, from, name)?,
        };
        self.resolve_from(from, target, tail)
    }

    pub fn resolve_from(
        &self,
        from: ModuleId,
        mut target: DeclarationId,
        tail: &[&str],
    ) -> Result<DeclarationId, PathError> {
        for name in tail {
            let DeclarationKind::Module(owner) = self.declarations[target.0].kind else {
                return Err(PathError::NotModule {
                    name: self.declarations[target.0].name.clone(),
                });
            };
            if *name == "super" {
                target = self.module_declarations
                    [self.modules[owner.0].parent.ok_or(PathError::NoParent)?.0];
            } else if *name == "self" {
                target = self.module_declarations[owner.0];
            } else {
                target = self.member(from, owner, name)?;
            }
        }
        Ok(target)
    }

    pub fn qualified_name(&self, declaration: DeclarationId) -> String {
        let declaration = &self.declarations[declaration.0];
        if let DeclarationKind::Module(module) = declaration.kind {
            self.modules[module.0].path.clone()
        } else {
            format!(
                "{}::{}",
                self.modules[declaration.home.0].path, declaration.name
            )
        }
    }
}
