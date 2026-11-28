//! Declaration-first module linking. Bindings are routes to declarations, not
//! copies of declarations; aliases never create new nominal/callable identities.
use crate::scope::ScopeSource;
use crate::symbol::{SymbolKind, SymbolOrigin};
use crate::{NameResolver, ProgramResolution, ResolutionResult, Symbol};
use compose_project::{ModuleGraph, ModuleId, ProjectDiagnostic};
use compose_syntax::ast::{
    AstNode, ClassDecl, ExtensionDecl, FnItem, ImportPath, InterfaceDecl, ModuleDecl, UseDecl,
};
use compose_syntax::{Span, SyntaxKind, SyntaxNode};
use compose_utils::id::ScopedIdStore;
use std::collections::{BTreeMap, BTreeSet};

compose_utils::define_scoped_id! {
    /// Identity of a declaration in one linked [`ProgramIndex`].
    pub struct DeclarationId;
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
/// Namespace role and downstream semantic kind of a declaration.
pub enum DeclarationKind {
    /// Module declaration targeting the identified graph module.
    Module(ModuleId),
    /// Function declaration.
    Function,
    /// Nominal class declaration.
    Class,
    /// Interface declaration.
    Interface,
    /// Named extension declaration.
    Extension,
}

#[derive(Clone, Debug)]
/// One canonical declaration collected before import resolution.
pub struct Declaration {
    /// Declared source name.
    pub name: String,
    /// Module where the declaration originates.
    pub home: ModuleId,
    /// Whether callers outside the home module's descendants may access it.
    pub public: bool,
    /// Declaration's semantic namespace role.
    pub kind: DeclarationKind,
    /// Full declaration span.
    pub span: Span,
    /// Span of the declared name.
    pub name_span: Span,
}

#[derive(Clone, Debug)]
/// Name route in one module, possibly introduced by an import or alias.
pub struct ImportBinding {
    /// Canonical declaration reached by this route.
    pub declaration: DeclarationId,
    /// The module owning this route, independent of the declaration's home.
    pub home: ModuleId,
    /// Visibility of this route, independent of the target declaration.
    pub public: bool,
    /// Name span that introduced the route.
    pub span: Span,
    /// Whether this route has its own explicit alias identity.
    pub explicit_alias: bool,
    /// Previous alias route in a re-export chain, when one must be preserved.
    pub target_binding: Option<Span>,
}

#[derive(Clone, Debug)]
/// Linked namespace information for one module graph node.
pub struct LinkedModule {
    /// Parent module, or `None` for the graph root.
    parent: Option<ModuleId>,
    /// Fully qualified diagnostic path.
    path: String,
    /// Unambiguous local names and import routes.
    bindings: BTreeMap<String, ImportBinding>,
    /// Names removed from `bindings` because distinct declarations conflict.
    ambiguous: BTreeSet<String>,
}

impl LinkedModule {
    /// Returns the graph parent used for ancestor visibility checks.
    #[must_use]
    pub const fn parent(&self) -> Option<ModuleId> {
        self.parent
    }

    /// Returns the fully qualified path used in resolution diagnostics.
    #[must_use]
    pub fn path(&self) -> &str {
        &self.path
    }

    /// Returns only names with one unambiguous declaration route.
    #[must_use]
    pub const fn bindings(&self) -> &BTreeMap<String, ImportBinding> {
        &self.bindings
    }

    /// Returns names excluded from lookup because their declarations conflict.
    #[must_use]
    pub const fn ambiguous(&self) -> &BTreeSet<String> {
        &self.ambiguous
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
/// Failure to resolve a qualified declaration path.
pub enum PathError {
    /// No path components were supplied.
    Empty,
    /// A module contains no accessible binding with `name`.
    Missing {
        /// Module in which lookup failed.
        module: ModuleId,
        /// Missing source name.
        name: String,
    },
    /// The binding exists but is not visible from the querying module.
    Private {
        /// Module that owns the inaccessible route.
        module: ModuleId,
        /// Inaccessible source name.
        name: String,
    },
    /// Multiple declarations/imports compete for the same name.
    Ambiguous {
        /// Module containing the conflicting routes.
        module: ModuleId,
        /// Ambiguous source name.
        name: String,
    },
    /// A non-final path component denotes a non-module declaration.
    NotModule {
        /// Non-module component encountered before the end of the path.
        name: String,
    },
    /// `super` was applied at the graph root.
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

impl ProgramResolution {
    /// Returns canonical declarations and immutable import routes.
    #[must_use]
    pub const fn index(&self) -> &ProgramIndex {
        &self.index
    }

    /// Returns explicit alias identities without permitting route replacement.
    #[must_use]
    pub const fn alias_symbols(&self) -> &BTreeMap<Span, crate::SymbolId> {
        &self.alias_symbols
    }

    /// Returns the project-graph module represented by a resolver-local module.
    #[must_use]
    pub fn graph_module(&self, module: crate::module::ModuleId) -> Option<ModuleId> {
        self.graph_modules.get(&module).copied()
    }

    pub(super) fn resolver_module(
        &self,
        graph_module: ModuleId,
    ) -> Option<crate::module::ModuleId> {
        self.resolver_modules.get(&graph_module).copied()
    }

    pub(crate) fn binding_symbol(&self, module: ModuleId, name: &str) -> Option<crate::SymbolId> {
        let binding = self.index.binding(module, name)?;
        Some(
            self.alias_symbols
                .get(&binding.span)
                .or_else(|| {
                    binding
                        .target_binding
                        .and_then(|span| self.alias_symbols.get(&span))
                })
                .copied()
                .unwrap_or_else(|| self.symbol(binding.declaration)),
        )
    }

    /// Returns the symbol allocated for an indexed declaration.
    ///
    /// # Panics
    ///
    /// Panics if `declaration` does not belong to this program's index.
    #[must_use]
    pub fn symbol(&self, declaration: DeclarationId) -> crate::SymbolId {
        self.symbols.symbol(declaration)
    }

    /// Returns the declaration represented by `symbol`, if it is canonical.
    ///
    /// Alias symbols are not canonical; canonicalize them through the symbol table first.
    #[must_use]
    pub fn declaration_for_symbol(&self, symbol: crate::SymbolId) -> Option<DeclarationId> {
        self.symbols.declaration(symbol)
    }

    /// Reports whether `symbol` belongs to a canonical program declaration.
    #[must_use]
    pub fn contains_symbol(&self, symbol: crate::SymbolId) -> bool {
        self.declaration_for_symbol(symbol).is_some()
    }

    /// Returns the root-qualified name of the declaration represented by `symbol`.
    ///
    /// Returns `None` when `symbol` is not a canonical program declaration.
    #[must_use]
    pub fn qualified_name(&self, symbol: crate::SymbolId) -> Option<String> {
        self.declaration_for_symbol(symbol)
            .map(|declaration| self.index.qualified_name(declaration))
    }
}

/// One-to-one pairing of indexed declarations with the symbols allocated for them.
///
/// Both directions are updated together, so a declaration and its symbol always map back to
/// each other.
#[derive(Clone, Debug, Default)]
pub(crate) struct DeclarationSymbols {
    /// Symbol allocated for each declaration.
    symbols: BTreeMap<DeclarationId, crate::SymbolId>,
    /// Declaration represented by each allocated symbol.
    declarations: fxhash::FxHashMap<crate::SymbolId, DeclarationId>,
}

impl DeclarationSymbols {
    /// Pairs `declaration` with its freshly allocated `symbol`.
    ///
    /// # Panics
    ///
    /// Panics if either side is already paired.
    fn insert(&mut self, declaration: DeclarationId, symbol: crate::SymbolId) {
        let previous_symbol = self.symbols.insert(declaration, symbol);
        let previous_declaration = self.declarations.insert(symbol, declaration);
        assert!(
            previous_symbol.is_none() && previous_declaration.is_none(),
            "declarations and symbols pair one-to-one"
        );
    }

    /// Returns the symbol paired with `declaration`.
    ///
    /// # Panics
    ///
    /// Panics if `declaration` was never paired.
    fn symbol(&self, declaration: DeclarationId) -> crate::SymbolId {
        self.symbols[&declaration]
    }

    /// Returns the declaration paired with `symbol`, if any.
    fn declaration(&self, symbol: crate::SymbolId) -> Option<DeclarationId> {
        self.declarations.get(&symbol).copied()
    }
}

impl NameResolver<'_, '_> {
    /// Returns linked-program state after program preparation has installed it.
    const fn program_resolution(&self) -> &ProgramResolution {
        self.modules
            .program()
            .expect("operation requires linked program resolution")
    }

    /// Returns mutable linked-program state after program preparation has installed it.
    const fn program_resolution_mut(&mut self) -> &mut ProgramResolution {
        self.modules
            .program_mut()
            .expect("operation requires linked program resolution")
    }

    /// Returns the project module paired with the active resolver module.
    const fn current_graph_module(&self) -> ModuleId {
        self.modules.graph()
    }

    pub(crate) fn bind_linked_ident(
        &mut self,
        name: compose_syntax::ast::Ident<'_>,
        symbol: crate::SymbolId,
    ) {
        if matches!(
            self.scopes.current().source(),
            ScopeSource::ModuleRoot { .. }
        ) && self
            .program_resolution()
            .index
            .is_ambiguous(self.modules.graph(), name.as_str())
        {
            return;
        }
        self.scopes.bind_lexical(name.get().clone(), symbol);
    }
    /// Resolve one declared tree against pre-collected declaration identities.
    /// All graph sources must already be indexed in the resolver's `ExprIdTable`.
    ///
    /// # Panics
    ///
    /// Panics if the expression table omits syntax from `graph`.
    #[must_use]
    pub fn resolve_program(mut self, graph: &ModuleGraph) -> ResolutionResult {
        let index = ProgramIndex::link(graph);
        for diagnostic in &index.diagnostics {
            self.sink.error(compose_library::SourceDiagnostic::error(
                diagnostic.span,
                diagnostic.message.clone(),
            ));
        }
        let (graph_modules, resolver_modules) = self.prepare_program_modules(graph, &index);
        let symbols = self.declare_program_symbols(graph, &index, &resolver_modules);
        let alias_symbols = self.declare_alias_symbols(&index, &symbols, &resolver_modules);
        self.link_alias_chains(&index, &alias_symbols);
        self.modules.set_program(ProgramResolution {
            index,
            symbols,
            alias_symbols,
            graph_modules,
            resolver_modules,
        });
        for (module_id, module) in graph.modules() {
            self.resolve_program_module(module_id, module);
        }
        self.result()
    }

    fn prepare_program_modules(
        &mut self,
        graph: &ModuleGraph,
        index: &ProgramIndex,
    ) -> (
        fxhash::FxHashMap<crate::module::ModuleId, ModuleId>,
        fxhash::FxHashMap<ModuleId, crate::module::ModuleId>,
    ) {
        self.modules.rename_current("root".into());
        let mut graph_modules = fxhash::FxHashMap::default();
        graph_modules.insert(self.modules.current(), graph.root_id());
        for (graph_id, _) in graph.modules().filter(|(id, _)| *id != graph.root_id()) {
            let resolver_id = self
                .modules
                .push(index.module(graph_id).path.clone().into());
            graph_modules.insert(resolver_id, graph_id);
        }
        let resolver_modules = graph_modules
            .iter()
            .map(|(resolver, graph)| (*graph, *resolver))
            .collect();
        (graph_modules, resolver_modules)
    }

    fn declare_program_symbols(
        &mut self,
        graph: &ModuleGraph,
        index: &ProgramIndex,
        resolver_modules: &fxhash::FxHashMap<ModuleId, crate::module::ModuleId>,
    ) -> DeclarationSymbols {
        let mut symbols = DeclarationSymbols::default();
        for (declaration_id, declaration) in index.declarations.iter() {
            let id = self.symbols.allocate();
            let origin = if declaration_id == index.root_declaration() {
                SymbolOrigin::Implicit
            } else {
                SymbolOrigin::Static(self.expr_id(declaration.name_span))
            };
            let mut symbol = Symbol::new(
                declaration.name.clone().into(),
                id,
                resolver_modules[&declaration.home],
                origin,
            );
            symbol.with_kind(match declaration.kind {
                DeclarationKind::Module(_) => SymbolKind::Module,
                DeclarationKind::Function => SymbolKind::Function,
                DeclarationKind::Class | DeclarationKind::Interface => SymbolKind::Type,
                DeclarationKind::Extension => SymbolKind::Extension,
            });
            if let DeclarationKind::Module(module) = declaration.kind {
                let source = &graph[module].source;
                if module == graph.root_id() || source.id() != graph[declaration.home].source.id() {
                    symbol.definition_location = Some((source.id(), 0..0));
                }
            }
            self.symbols.insert(symbol);
            if declaration_id != index.root_declaration() {
                self.symbols
                    .bind_expression(self.expr_id(declaration.name_span), id);
            }
            symbols.insert(declaration_id, id);
        }
        symbols
    }

    fn declare_alias_symbols(
        &mut self,
        index: &ProgramIndex,
        symbols: &DeclarationSymbols,
        resolver_modules: &fxhash::FxHashMap<ModuleId, crate::module::ModuleId>,
    ) -> BTreeMap<Span, crate::SymbolId> {
        let mut alias_symbols = BTreeMap::new();
        for module in &index.modules {
            for (name, binding) in &module.bindings {
                if binding.explicit_alias {
                    let id = self.symbols.allocate();
                    let target = symbols.symbol(binding.declaration);
                    let mut alias = Symbol::new(
                        name.clone().into(),
                        id,
                        resolver_modules[&binding.home],
                        SymbolOrigin::Import(self.expr_id(binding.span)),
                    );
                    alias
                        .with_kind(self.symbol(target).symbol_kind)
                        .alias_of(target);
                    self.symbols.insert(alias);
                    alias_symbols.insert(binding.span, id);
                }
            }
        }
        alias_symbols
    }

    fn link_alias_chains(
        &mut self,
        index: &ProgramIndex,
        alias_symbols: &BTreeMap<Span, crate::SymbolId>,
    ) {
        for module in &index.modules {
            for binding in module
                .bindings
                .values()
                .filter(|binding| binding.explicit_alias)
            {
                if let Some(target) = binding
                    .target_binding
                    .and_then(|span| alias_symbols.get(&span))
                {
                    self.symbols
                        .get_mut(alias_symbols[&binding.span])
                        .expect("explicit alias symbol should be declared")
                        .alias_of(*target);
                }
            }
        }
    }

    fn resolve_program_module(
        &mut self,
        module_id: ModuleId,
        module: &compose_project::ModuleNode,
    ) {
        self.modules.select_linked(module_id);
        self.scopes
            .enter_frame(ScopeSource::module(self.modules.current()));
        self.scopes.cover_module_body(module.body);
        let body = module.body_node();
        let imports: Vec<_> = body.children().filter_map(SyntaxNode::cast).collect();
        self.resolve_code(
            body.children().filter_map(SyntaxNode::cast).collect(),
            body.children().filter_map(SyntaxNode::cast).collect(),
            body.children().filter_map(SyntaxNode::cast).collect(),
            body.children().filter_map(SyntaxNode::cast).collect(),
            body.children().filter_map(SyntaxNode::cast).collect(),
            body.children().filter_map(SyntaxNode::cast).collect(),
            &imports,
        );
        self.scopes.exit_frame();
    }

    fn source_path(&self, components: &[&str]) -> Result<DeclarationId, PathError> {
        let program = self.program_resolution();
        let module = self.current_graph_module();
        let Some((head, tail)) = components.split_first() else {
            return Err(PathError::Empty);
        };
        if !matches!(*head, "root" | "self" | "super")
            && let Some(symbol) = self.get(head)
        {
            let declaration = program
                .declaration_for_symbol(self.symbols.canonical(symbol))
                .ok_or_else(|| PathError::NotModule {
                    name: (*head).into(),
                })?;
            return program.index.resolve_from(module, declaration, tail);
        }
        program.index.resolve_path(module, components)
    }

    fn source_symbol(&self, components: &[&str]) -> Result<crate::SymbolId, PathError> {
        let program = self.program_resolution();
        let declaration = self.source_path(components)?;
        if components.len() == 1 {
            if let Some(symbol) = self.get(components[0]) {
                return Ok(symbol);
            }
        } else {
            let parent = self.source_path(&components[..components.len() - 1])?;
            if let DeclarationKind::Module(module) = program.index.declaration(parent).kind
                && let Some(symbol) = program.binding_symbol(
                    module,
                    components
                        .last()
                        .expect("qualified path has a final component"),
                )
            {
                return Ok(symbol);
            }
        }
        Ok(program.symbol(declaration))
    }

    pub(crate) fn resolve_imports(&mut self, imports: &[UseDecl<'_>]) {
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
                match self.source_symbol(&components) {
                    Ok(target) => {
                        let (name, span) = path
                            .alias
                            .as_ref()
                            .or_else(|| path.components.last())
                            .expect("nonempty import leaf");
                        if matches!(
                            self.scopes.current().source(),
                            ScopeSource::ModuleRoot { .. }
                        ) && self
                            .program_resolution()
                            .index
                            .is_ambiguous(self.current_graph_module(), name.as_str())
                        {
                            continue;
                        }
                        if self.scopes.current().get(name).is_some_and(|existing| {
                            self.symbols.canonical(existing) != self.symbols.canonical(target)
                        }) {
                            self.sink.error(compose_library::SourceDiagnostic::error(
                                *span,
                                format!("conflicting import binding `{name}`"),
                            ));
                            continue;
                        }
                        // Record every source segment separately, before binding the alias.
                        for (position, (_, source_span)) in path.components.iter().enumerate() {
                            if let Ok(symbol) = self.source_symbol(&components[..=position]) {
                                let expr_id = self.expr_id(*source_span);
                                self.symbols.record_usage(expr_id, symbol);
                            }
                        }
                        let symbol = if path.alias.is_some() {
                            if let Some(symbol) = self.program_resolution().alias_symbols.get(span)
                            {
                                *symbol
                            } else {
                                let id = self.symbols.allocate();
                                let mut alias = Symbol::new(
                                    name.clone(),
                                    id,
                                    self.modules.current(),
                                    SymbolOrigin::Import(self.expr_id(*span)),
                                );
                                alias
                                    .with_kind(self.symbol(target).symbol_kind)
                                    .alias_of(target);
                                self.symbols.insert(alias);
                                self.program_resolution_mut()
                                    .alias_symbols
                                    .insert(*span, id);
                                id
                            }
                        } else {
                            target
                        };
                        self.scopes.bind_lexical(name.clone(), symbol);
                        self.symbols.bind_expression(self.expr_id(*span), symbol);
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

    /// Returns the binding named by the leading segments of a type path, if any.
    ///
    /// A single segment may be a contextual `Self` or lexical binding that the linked
    /// program does not index, such as a generic parameter.
    fn type_path_prefix(&self, prefix: &[&str]) -> Option<crate::SymbolId> {
        if let [head] = prefix
            && !matches!(*head, "root" | "self" | "super")
        {
            return self
                .captures
                .self_type()
                .filter(|_| *head == "Self")
                .or_else(|| self.get(head));
        }
        self.source_symbol(prefix).ok()
    }

    /// Resolves a multi-segment type path through its module prefix.
    ///
    /// A segment naming a type ends the prefix: the one segment after it is an associated
    /// member and stays unbound here, because selecting it depends on the owner's interface
    /// bounds.
    pub(crate) fn resolve_type_path(&mut self, names: &[compose_syntax::ast::Ident<'_>]) {
        let components: Vec<_> = names.iter().map(|name| name.as_str()).collect();
        for (position, name) in names.iter().enumerate().take(names.len().saturating_sub(1)) {
            let Some(symbol) = self.type_path_prefix(&components[..=position]) else {
                continue;
            };
            let expr_id = self.expr_id(name.span());
            self.symbols.record_usage(expr_id, symbol);
            if self.symbol(self.symbols.canonical(symbol)).symbol_kind == SymbolKind::Type {
                if let Some(extra) = names.get(position + 2) {
                    self.sink.error(compose_library::SourceDiagnostic::error(
                        extra.span(),
                        "qualify a nested projection as `<Target as Interface>::Member`",
                    ));
                }
                return;
            }
        }
        match self.source_path(&components) {
            Ok(declaration) => {
                let symbol = self
                    .source_symbol(&components)
                    .unwrap_or_else(|_| self.program_resolution().symbol(declaration));
                let name = names.last().expect("nonempty type path");
                let expr_id = self.expr_id(name.span());
                self.symbols.record_usage(expr_id, symbol);
                if self.symbol(symbol).symbol_kind != SymbolKind::Type {
                    self.sink.error(compose_library::SourceDiagnostic::error(
                        name.span(),
                        "expected a type in qualified annotation",
                    ));
                }
            }
            Err(error) => self.sink.error(compose_library::SourceDiagnostic::error(
                names.last().expect("type path should be nonempty").span(),
                error.to_string(),
            )),
        }
    }

    pub(crate) fn resolve_module_member(&mut self, path: compose_syntax::ast::PathAccess<'_>) {
        let target_expression = self.expr_id(path.target().span());
        let Some(target) = self.symbols.expression(target_expression) else {
            return;
        };
        let target = self.symbols.canonical(target);
        let program = self.program_resolution();
        let Some(declaration) = program.declaration_for_symbol(target) else {
            return;
        };
        let DeclarationKind::Module(owner) = program.index.declaration(declaration).kind else {
            return;
        };
        let module = self.current_graph_module();
        match program
            .index
            .resolve_from(module, declaration, &[path.member().as_str()])
        {
            Ok(declaration) => {
                let symbol = program
                    .binding_symbol(owner, path.member().as_str())
                    .unwrap_or_else(|| program.symbol(declaration));
                self.symbols
                    .bind_expression(self.expr_id(path.span()), symbol);
                let expr_id = self.expr_id(path.member().span());
                self.symbols.record_usage(expr_id, symbol);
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
        if !matches!(name.as_str(), "root" | "self" | "super") {
            return false;
        }
        match self
            .program_resolution()
            .index
            .resolve_path(self.current_graph_module(), &[name.as_str()])
        {
            Ok(declaration) => {
                let symbol = self.program_resolution().symbol(declaration);
                let expr_id = self.expr_id(name.span());
                self.symbols.record_usage(expr_id, symbol);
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
    /// Linked namespace for every graph module, indexed by [`ModuleId`].
    modules: Vec<LinkedModule>,
    /// Canonical modules, functions, classes, and interfaces.
    declarations: ScopedIdStore<DeclarationId, Declaration>,
    /// Project/link errors retained alongside partial index data.
    diagnostics: Vec<ProjectDiagnostic>,
    module_declarations: Vec<DeclarationId>,
    /// Import/path syntax span to its canonical target declaration.
    imports: BTreeMap<Span, DeclarationId>,
}

struct PendingImport {
    home: ModuleId,
    public: bool,
    path: ImportPath,
    span: Span,
}

impl ProgramIndex {
    /// Returns the linked namespace for `id`.
    fn module(&self, id: ModuleId) -> &LinkedModule {
        &self.modules[id.index()]
    }

    /// Returns the unambiguous binding named `name` in `module`.
    fn binding(&self, module: ModuleId, name: &str) -> Option<&ImportBinding> {
        self.module(module).bindings.get(name)
    }

    /// Reports whether `name` was excluded because declarations conflict in `module`.
    fn is_ambiguous(&self, module: ModuleId, name: &str) -> bool {
        self.module(module).ambiguous.contains(name)
    }

    /// Returns linked namespaces in graph-module identity order.
    #[must_use]
    pub fn modules(&self) -> &[LinkedModule] {
        &self.modules
    }

    /// Returns retained linking diagnostics without modifying the index.
    #[must_use]
    pub fn diagnostics(&self) -> &[ProjectDiagnostic] {
        &self.diagnostics
    }

    /// Returns canonical targets of resolved import syntax.
    #[must_use]
    pub const fn imports(&self) -> &BTreeMap<Span, DeclarationId> {
        &self.imports
    }
    /// Returns declarations and their identities in collection order.
    pub fn declarations(&self) -> impl Iterator<Item = (DeclarationId, &Declaration)> {
        self.declarations.iter()
    }

    /// Returns declaration metadata for `id`.
    #[must_use]
    pub fn declaration(&self, id: DeclarationId) -> &Declaration {
        &self.declarations[id]
    }

    fn root_declaration(&self) -> DeclarationId {
        self.module_declarations[0]
    }

    fn path_binding(&self, from: ModuleId, components: &[&str]) -> Option<&ImportBinding> {
        let (last, prefix) = components.split_last()?;
        let owner = if prefix.is_empty() {
            from
        } else {
            match self.declarations[self.resolve_path(from, prefix).ok()?].kind {
                DeclarationKind::Module(module) => module,
                _ => return None,
            }
        };
        self.resolve_path(from, components).ok()?;
        self.modules[owner.index()].bindings.get(*last)
    }
    /// Collects declarations and resolves imports for a production module graph.
    ///
    /// All declarations are allocated before imports, permitting forward and
    /// mutually recursive references. Alias/re-export chains are resolved to a
    /// bounded fixed point; cycles remain diagnostics in the returned index.
    ///
    /// # Panics
    ///
    /// Panics if the module graph does not enumerate parents before children.
    #[must_use]
    pub fn link(graph: &ModuleGraph) -> Self {
        let mut index = Self {
            modules: Vec::new(),
            declarations: ScopedIdStore::new(),
            diagnostics: graph.diagnostics.clone(),
            module_declarations: Vec::new(),
            imports: BTreeMap::new(),
        };
        index.collect_modules(graph);
        let pending = index.collect_module_contents(graph);
        index.resolve_import_frontier(pending);
        index
    }

    fn collect_modules(&mut self, graph: &ModuleGraph) {
        // Allocate every module before importing anything; references may point
        // forward or participate in legitimate mutual recursion.
        for (id, module) in graph.modules() {
            let path = module.parent.map_or_else(
                || "root".into(),
                |parent| format!("{}::{}", self.modules[parent.index()].path, module.name),
            );
            self.modules.push(LinkedModule {
                parent: module.parent,
                path,
                bindings: BTreeMap::new(),
                ambiguous: BTreeSet::new(),
            });
            let naming = module.parent.and_then(|parent| {
                graph[parent]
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
            let declaration_id = self.declarations.push(declaration);
            self.module_declarations.push(declaration_id);
        }
    }

    fn collect_module_contents(&mut self, graph: &ModuleGraph) -> Vec<PendingImport> {
        let mut pending = Vec::new();
        for (home, module) in graph.modules() {
            for child in &module.children {
                let id = self.module_declarations[child.index()];
                let declaration = &self.declarations[id];
                self.insert(
                    home,
                    declaration.name.clone(),
                    ImportBinding {
                        declaration: id,
                        home,
                        public: declaration.public,
                        span: declaration.name_span,
                        explicit_alias: false,
                        target_binding: None,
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
                } else if let Some(item) = node.cast::<ExtensionDecl<'_>>() {
                    item.try_name()
                        .map(|name| (name, item.is_public(), DeclarationKind::Extension))
                } else {
                    None
                };
                if let Some((name, public, kind)) = item {
                    let id = self.declarations.push(Declaration {
                        name: name.as_str().into(),
                        home,
                        public,
                        kind,
                        span: node.span(),
                        name_span: name.span(),
                    });
                    self.insert(
                        home,
                        name.as_str().into(),
                        ImportBinding {
                            declaration: id,
                            home,
                            public,
                            span: name.span(),
                            explicit_alias: false,
                            target_binding: None,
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
                    self.reject_nested_public_use(node);
                }
            }
        }
        pending
    }

    fn resolve_import_frontier(&mut self, mut pending: Vec<PendingImport>) {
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
                match self.link_import(&import, &components) {
                    Ok(()) => {}
                    Err(PathError::Missing { .. }) => deferred.push(import),
                    Err(error) => self.error(import.span, error.to_string()),
                }
            }
            if deferred.is_empty() {
                return;
            }
            if deferred.len() == before {
                self.reject_unresolved_imports(deferred);
                return;
            }
            pending = deferred;
        }
    }

    fn link_import(
        &mut self,
        import: &PendingImport,
        components: &[&str],
    ) -> Result<(), PathError> {
        match self.resolve_path(import.home, components) {
            Ok(declaration) => {
                let target = &self.declarations[declaration];
                if import.public && !target.public {
                    self.error(
                        import.span,
                        "`pub use` cannot widen a private declaration's visibility",
                    );
                    return Ok(());
                }
                let (name, span) = import.path.alias.as_ref().map_or_else(
                    || {
                        let (name, span) =
                            import.path.components.last().expect("nonempty import leaf");
                        (name.to_string(), *span)
                    },
                    |(name, span)| (name.to_string(), *span),
                );
                let target_binding = self.path_binding(import.home, components).map(|binding| {
                    if binding.explicit_alias {
                        binding.span
                    } else {
                        binding.target_binding.unwrap_or(binding.span)
                    }
                });
                self.insert(
                    import.home,
                    name,
                    ImportBinding {
                        declaration,
                        home: import.home,
                        public: import.public,
                        span,
                        explicit_alias: import.path.alias.is_some(),
                        target_binding,
                    },
                );
                self.imports.insert(import.path.span, declaration);
                if let Some((_, span)) = &import.path.alias {
                    self.imports.insert(*span, declaration);
                }
                Ok(())
            }
            Err(error) => Err(error),
        }
    }

    fn reject_unresolved_imports(&mut self, imports: Vec<PendingImport>) {
        for import in imports {
            let components: Vec<_> = import
                .path
                .components
                .iter()
                .map(|(name, _)| name.as_str())
                .collect();
            let message = self
                .resolve_path(import.home, &components)
                .expect_err("unresolved import frontier")
                .to_string();
            self.error(
                import.span,
                format!(
                    "{message}; import/alias/re-export chains must reach a declaration (cycles are not allowed)"
                ),
            );
        }
    }

    fn error(&mut self, span: Span, message: impl Into<String>) {
        self.diagnostics.push(ProjectDiagnostic {
            span,
            message: message.into(),
        });
    }

    fn insert(&mut self, home: ModuleId, name: String, binding: ImportBinding) {
        if self.modules[home.index()].ambiguous.contains(&name) {
            self.error(
                binding.span,
                format!("conflicting declarations/imports for `{name}`"),
            );
            return;
        }
        if let Some(existing) = self.modules[home.index()].bindings.get_mut(&name) {
            if existing.declaration == binding.declaration {
                existing.public |= binding.public;
            } else {
                self.modules[home.index()].bindings.remove(&name);
                self.modules[home.index()].ambiguous.insert(name.clone());
                self.error(
                    binding.span,
                    format!("conflicting declarations/imports for `{name}`"),
                );
            }
        } else {
            self.modules[home.index()].bindings.insert(name, binding);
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

    /// Returns whether `module` is `ancestor` or lies beneath it.
    #[must_use]
    pub fn is_descendant(&self, mut module: ModuleId, ancestor: ModuleId) -> bool {
        loop {
            if module == ancestor {
                return true;
            }
            let Some(parent) = self.modules[module.index()].parent else {
                return false;
            };
            module = parent;
        }
    }

    /// Returns whether `binding` is visible from `from`.
    #[must_use]
    pub fn accessible(&self, from: ModuleId, binding: &ImportBinding) -> bool {
        binding.public || self.is_descendant(from, binding.home)
    }

    /// Resolves one member of `owner`, enforcing ambiguity and visibility rules.
    ///
    /// # Errors
    ///
    /// Returns a path error when the member is missing, ambiguous, or private.
    pub fn member(
        &self,
        from: ModuleId,
        owner: ModuleId,
        name: &str,
    ) -> Result<DeclarationId, PathError> {
        if self.modules[owner.index()].ambiguous.contains(name) {
            return Err(PathError::Ambiguous {
                module: owner,
                name: name.into(),
            });
        }
        let binding = self.modules[owner.index()]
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
    ///
    /// # Errors
    ///
    /// Returns a path error when a segment is missing, inaccessible, ambiguous,
    /// or does not denote a module where another segment follows.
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
            "self" => self.module_declarations[from.index()],
            "super" => {
                self.module_declarations[self.modules[from.index()]
                    .parent
                    .ok_or(PathError::NoParent)?
                    .index()]
            }
            name => self.member(from, from, name)?,
        };
        self.resolve_from(from, target, tail)
    }

    /// Continues resolution from an already resolved declaration.
    ///
    /// Every component in `tail` requires the current target to be a module.
    ///
    /// # Errors
    ///
    /// Returns a path error when traversal cannot continue through `target`.
    pub fn resolve_from(
        &self,
        from: ModuleId,
        mut target: DeclarationId,
        tail: &[&str],
    ) -> Result<DeclarationId, PathError> {
        for name in tail {
            let DeclarationKind::Module(owner) = self.declarations[target].kind else {
                return Err(PathError::NotModule {
                    name: self.declarations[target].name.clone(),
                });
            };
            if *name == "super" {
                target = self.module_declarations[self.modules[owner.index()]
                    .parent
                    .ok_or(PathError::NoParent)?
                    .index()];
            } else if *name == "self" {
                target = self.module_declarations[owner.index()];
            } else {
                target = self.member(from, owner, name)?;
            }
        }
        Ok(target)
    }

    /// Returns the root-qualified diagnostic name of `declaration`.
    #[must_use]
    pub fn qualified_name(&self, declaration: DeclarationId) -> String {
        let declaration = &self.declarations[declaration];
        if let DeclarationKind::Module(module) = declaration.kind {
            self.modules[module.index()].path.clone()
        } else {
            format!(
                "{}::{}",
                self.modules[declaration.home.index()].path,
                declaration.name
            )
        }
    }
}
