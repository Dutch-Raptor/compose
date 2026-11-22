//! Resolver-owned symbol, scope, module, and capture state.

use super::ProgramResolution;
use crate::expr_id::ExprId;
use crate::module::{Module, ModuleId};
use crate::scope::{Frames, Scope, ScopeId, ScopeSource};
use crate::symbol::{Symbol, SymbolKind, SymbolOrigin, SymbolTable, SymbolUsage, UnresolvedSymbol};
use compose_syntax::Span;
use compose_typeinfo::SymbolId;
use compose_utils::id::IdAllocator;
use ecow::EcoString;
use fxhash::{FxHashMap, FxHashSet};

/// One active lambda's local bindings and synthesized captures.
struct LambdaFrame {
    /// Lambda expression that owns captures introduced in this frame.
    expression: ExprId,
    /// Lexical scope where synthetic capture bindings are installed.
    scope: ScopeId,
    /// Parameters, locals, and transitive captures owned by this lambda.
    locals: FxHashSet<SymbolId>,
    /// Synthetic binding already allocated for each captured source binding.
    captures: FxHashMap<SymbolId, SymbolId>,
}

/// Owns symbol identities and every resolution table keyed by them.
pub(super) struct Symbols {
    /// Metadata for every allocated binding identity.
    table: SymbolTable,
    /// Allocator for resolver-owned binding identities.
    ids: IdAllocator<SymbolId>,
    /// Binding selected for each successfully resolved expression.
    expressions: FxHashMap<ExprId, SymbolId>,
    /// Successful source uses retained for references and debug diagnostics.
    usages: Vec<SymbolUsage>,
    /// Failed lookups retained for diagnostics and later recovery.
    unresolved: Vec<UnresolvedSymbol>,
}

impl Symbols {
    /// Transfers the symbol table and every identity-indexed traversal fact together.
    pub(super) fn finish(self) -> super::result::SymbolFacts {
        super::result::SymbolFacts::new(self.table, self.usages, self.unresolved, self.expressions)
    }

    /// Creates empty symbol storage for one resolver traversal.
    pub(super) fn new() -> Self {
        Self {
            table: SymbolTable::new(),
            ids: IdAllocator::new(),
            expressions: FxHashMap::default(),
            usages: Vec::new(),
            unresolved: Vec::new(),
        }
    }

    /// Allocates the next binding identity in this resolver's domain.
    pub(super) fn allocate(&mut self) -> SymbolId {
        self.ids.allocate()
    }

    /// Inserts symbol metadata and returns its stored mutable view.
    pub(super) fn insert(&mut self, symbol: Symbol) -> &mut Symbol {
        self.table.insert(symbol)
    }

    /// Returns symbol metadata for an allocated identity.
    pub(super) fn get(&self, id: SymbolId) -> Option<&Symbol> {
        self.table.get(id)
    }

    /// Returns mutable symbol metadata for an allocated identity.
    pub(super) fn get_mut(&mut self, id: SymbolId) -> Option<&mut Symbol> {
        self.table.get_mut(id)
    }

    /// Follows aliases to the canonical declaration identity.
    pub(super) fn canonical(&self, id: SymbolId) -> SymbolId {
        self.table.canonical(id)
    }

    /// Associates source syntax with the binding selected for it.
    pub(super) fn bind_expression(&mut self, expression: ExprId, symbol: SymbolId) {
        self.expressions.insert(expression, symbol);
    }

    /// Returns the binding already selected for source syntax.
    pub(super) fn expression(&self, expression: ExprId) -> Option<SymbolId> {
        self.expressions.get(&expression).copied()
    }

    /// Records one successful source use and its selected binding.
    pub(super) fn record_usage(&mut self, expression: ExprId, symbol: SymbolId) {
        self.usages.push(SymbolUsage {
            symbol_id: symbol,
            expr_id: expression,
        });
        self.bind_expression(expression, symbol);
    }

    /// Records a failed lookup and returns it for diagnostic enrichment.
    pub(super) fn record_unresolved(
        &mut self,
        name: EcoString,
        expression: ExprId,
        scope: ScopeSource,
    ) -> &mut UnresolvedSymbol {
        self.unresolved
            .push(UnresolvedSymbol::new(name, expression, scope));
        self.unresolved
            .last_mut()
            .expect("unresolved symbol inserted")
    }
}

/// Owns lexical/flow scopes together with their identity allocation.
pub(super) struct Scopes {
    /// Active lexical and flow scopes, retained as completed output.
    frames: Frames,
    /// Allocator for lexical and flow scope identities.
    ids: IdAllocator<ScopeId>,
    /// Scope containing library globals and checker-provided builtins.
    global: Scope,
    /// Source covered by each module-root scope; no expression identifies these regions.
    module_regions: Vec<(Span, ScopeId)>,
}

impl Scopes {
    /// Creates empty traversal frames and the global namespace scope.
    pub(super) fn new(global_module: ModuleId) -> Self {
        let mut ids = IdAllocator::new();
        Self {
            frames: Frames::new(),
            global: Scope::new_lexical(ids.allocate(), ScopeSource::module(global_module), None),
            ids,
            module_regions: Vec::new(),
        }
    }

    /// Enters a root frame with a freshly allocated scope identity.
    pub(super) fn enter_frame(&mut self, source: ScopeSource) {
        self.frames.enter_frame(self.ids.allocate(), source);
    }

    /// Records that the active module-root scope covers `body`.
    pub(super) fn cover_module_body(&mut self, body: Span) {
        let scope = self.current().id();
        self.module_regions.push((body, scope));
    }

    /// Exits the active root frame.
    pub(super) fn exit_frame(&mut self) {
        self.frames.exit_frame();
    }

    /// Enters a flow scope with a freshly allocated identity.
    pub(super) fn enter_flow(&mut self, source: ScopeSource) {
        self.frames.enter_flow(source, self.ids.allocate());
    }

    /// Exits the active flow scope.
    pub(super) fn exit_flow(&mut self) {
        self.frames.exit_flow();
    }

    /// Enters a lexical scope and returns its fresh identity.
    pub(super) fn enter_lexical(&mut self, source: ScopeSource) -> ScopeId {
        let scope = self.ids.allocate();
        self.frames.enter_lexical(source, scope);
        scope
    }

    /// Exits the active lexical scope.
    pub(super) fn exit_lexical(&mut self) {
        self.frames.exit_lexical();
    }

    /// Reports whether traversal currently has a flow scope.
    pub(super) fn in_flow(&self) -> bool {
        self.frames.in_flow()
    }

    /// Returns the active scope.
    pub(super) fn current(&self) -> &Scope {
        self.frames.current()
    }

    /// Resolves a name through active lexical and flow scopes.
    pub(super) fn get(&self, name: &str) -> Option<SymbolId> {
        self.frames.get(name)
    }

    /// Resolves a name from the global namespace.
    pub(super) fn get_global(&self, name: &str) -> Option<SymbolId> {
        self.global.get(name)
    }

    /// Adds a binding to the global namespace.
    pub(super) fn bind_global(&mut self, name: EcoString, symbol: SymbolId) {
        self.global.bind(name, symbol);
    }

    /// Adds a binding to the active lexical scope.
    pub(super) fn bind_lexical(&mut self, name: EcoString, symbol: SymbolId) {
        self.frames.bind_lexical(name, symbol);
    }

    /// Adds a binding to the active flow scope.
    pub(super) fn bind_flow(&mut self, name: EcoString, symbol: SymbolId) {
        self.frames
            .bind_flow(name, symbol)
            .expect("flow binding requires an active flow scope");
    }

    /// Adds a binding to a named enclosing lexical scope.
    pub(super) fn bind_in_lexical(&mut self, scope: ScopeId, name: EcoString, symbol: SymbolId) {
        self.frames.bind_in_lexical(scope, name, symbol);
    }

    /// Transfers active and exited scopes, with the module bodies their roots cover.
    pub(super) fn completed(self) -> (Vec<Scope>, Vec<(Span, ScopeId)>) {
        (self.frames.into_scopes(), self.module_regions)
    }
}

/// Owns resolver-local modules and linked-program context.
pub(super) struct Modules {
    /// Resolver-local module metadata, with the global module first.
    entries: Vec<Module>,
    /// Allocator for resolver-local module identities.
    ids: IdAllocator<ModuleId>,
    /// Module containing library globals and checker-provided builtins.
    global: ModuleId,
    /// Module whose syntax the traversal is currently resolving.
    current: ModuleId,
    /// Linked-program routes and predeclared symbols, installed once program preparation
    /// has allocated declarations and aliases.
    program: Option<ProgramResolution>,
    /// Project module corresponding to `current` in linked mode.
    graph: Option<compose_project::ModuleId>,
}

impl Modules {
    /// Creates the global namespace and initial standalone source module.
    pub(super) fn new(global_name: EcoString) -> Self {
        let mut ids = IdAllocator::new();
        let global = ids.allocate();
        let current = ids.allocate();
        Self {
            entries: vec![
                Module {
                    name: global_name,
                    id: global,
                },
                Module {
                    name: "main".into(),
                    id: current,
                },
            ],
            ids,
            global,
            current,
            program: None,
            graph: None,
        }
    }

    /// Returns the library/global module identity.
    pub(super) const fn global(&self) -> ModuleId {
        self.global
    }

    /// Returns the source module currently being traversed.
    pub(super) const fn current(&self) -> ModuleId {
        self.current
    }

    /// Returns the current project module in linked mode.
    pub(super) const fn graph(&self) -> compose_project::ModuleId {
        self.graph
            .expect("operation requires a current project module")
    }

    /// Returns linked-program context, or `None` before it is installed.
    pub(super) const fn program(&self) -> Option<&ProgramResolution> {
        self.program.as_ref()
    }

    /// Returns mutable linked-program context.
    pub(super) const fn program_mut(&mut self) -> Option<&mut ProgramResolution> {
        self.program.as_mut()
    }

    /// Installs linked-program context after declarations and aliases are allocated.
    pub(super) fn set_program(&mut self, program: ProgramResolution) {
        assert!(self.program.is_none(), "linked program already installed");
        assert_eq!(
            program.resolver_modules.len(),
            program.graph_modules.len(),
            "module routes must be bijective"
        );
        for (graph, resolver) in &program.resolver_modules {
            assert_eq!(
                program.graph_modules.get(resolver),
                Some(graph),
                "module route directions must agree"
            );
            assert!(
                self.entries.iter().any(|module| module.id == *resolver),
                "module route must name a stored module"
            );
        }
        self.program = Some(program);
    }

    /// Selects the project and resolver module traversed next.
    pub(super) fn select_linked(&mut self, graph: compose_project::ModuleId) {
        let resolver = self
            .program
            .as_ref()
            .and_then(|program| program.resolver_module(graph))
            .expect("linked graph module must have a resolver route");
        self.graph = Some(graph);
        self.current = resolver;
    }

    /// Renames the source module selected for traversal.
    pub(super) fn rename_current(&mut self, name: EcoString) {
        self.entries
            .iter_mut()
            .find(|module| module.id == self.current)
            .expect("current resolver module should exist")
            .name = name;
    }

    /// Allocates and stores one resolver-local module.
    pub(super) fn push(&mut self, name: EcoString) -> ModuleId {
        let id = self.ids.allocate();
        self.entries.push(Module { name, id });
        id
    }

    /// Transfers namespace metadata and its matching linked-program routes.
    ///
    /// # Panics
    ///
    /// Panics if no linked program was installed.
    pub(super) fn finish(self) -> (Vec<Module>, ProgramResolution) {
        (
            self.entries,
            self.program
                .expect("resolution installs a linked program before finishing"),
        )
    }
}

/// Owns contextual `Self` and nested callable-capture state.
pub(super) struct Captures {
    /// Innermost-first lookup stack for the contextual `Self` type.
    self_types: Vec<SymbolId>,
    /// Active lambda boundaries used to synthesize transitive captures.
    frames: Vec<LambdaFrame>,
    /// Final capture bindings grouped by their owning lambda expression.
    by_lambda: FxHashMap<ExprId, Vec<SymbolId>>,
    /// Lambda-stack depths below which named functions must not capture.
    floors: Vec<usize>,
}

impl Captures {
    /// Creates empty callable context for one traversal.
    pub(super) fn new() -> Self {
        Self {
            self_types: Vec::new(),
            frames: Vec::new(),
            by_lambda: FxHashMap::default(),
            floors: vec![0],
        }
    }

    /// Returns the contextual `Self` binding, if one is active.
    pub(super) fn self_type(&self) -> Option<SymbolId> {
        self.self_types.last().copied()
    }

    /// Enters a declaration context that supplies `Self`.
    pub(super) fn push_self_type(&mut self, symbol: SymbolId) {
        self.self_types.push(symbol);
    }

    /// Exits the innermost declaration context that supplied `Self`.
    pub(super) fn pop_self_type(&mut self) {
        self.self_types.pop();
    }

    /// Enters a lambda capture boundary.
    pub(super) fn enter_lambda(&mut self, expression: ExprId, scope: ScopeId) {
        self.frames.push(LambdaFrame {
            expression,
            scope,
            locals: FxHashSet::default(),
            captures: FxHashMap::default(),
        });
    }

    /// Exits the innermost lambda capture boundary.
    pub(super) fn exit_lambda(&mut self) {
        self.frames.pop();
    }

    /// Prevents a named function from capturing through enclosing lambdas.
    pub(super) fn enter_named_function(&mut self) {
        self.floors.push(self.frames.len());
    }

    /// Restores capture visibility after resolving a named function.
    pub(super) fn exit_named_function(&mut self) {
        self.floors.pop();
    }

    /// Records a binding as local to the innermost capturable lambda.
    pub(super) fn record_local(&mut self, symbol: SymbolId) {
        if self.frames.len() > *self.floors.last().unwrap_or(&0)
            && let Some(frame) = self.frames.last_mut()
        {
            frame.locals.insert(symbol);
        }
    }

    /// Synthesizes every transitive capture required to use `source` here.
    pub(super) fn capture(
        &mut self,
        mut source: SymbolId,
        name: &EcoString,
        module: ModuleId,
        symbols: &mut Symbols,
        scopes: &mut Scopes,
    ) -> SymbolId {
        let floor = *self.floors.last().unwrap_or(&0);
        // A lambda-owned symbol crosses only boundaries nested inside its owner.
        // Starting after that owner prevents an outer lambda capturing an inner local.
        let start = self.frames[floor..]
            .iter()
            .rposition(|frame| frame.locals.contains(&source))
            .map_or(floor, |owner| floor + owner + 1);
        for index in start..self.frames.len() {
            let capturable = symbols.get(source).is_some_and(|symbol| {
                symbol.symbol_origin.should_capture()
                    && matches!(symbol.symbol_kind, SymbolKind::Local | SymbolKind::Param)
            });
            if !capturable {
                continue;
            }
            if let Some(existing) = self.frames[index].captures.get(&source).copied() {
                source = existing;
                continue;
            }

            let capture = symbols.allocate();
            let expression = self.frames[index].expression;
            let scope = self.frames[index].scope;
            let symbol = Symbol::new(
                name.clone(),
                capture,
                module,
                SymbolOrigin::Capture {
                    capture_decl: expression,
                    source,
                },
            );
            scopes.bind_in_lexical(scope, name.clone(), capture);
            symbols.insert(symbol);
            self.frames[index].captures.insert(source, capture);
            self.frames[index].locals.insert(capture);
            self.by_lambda.entry(expression).or_default().push(capture);
            source = capture;
        }
        source
    }

    /// Transfers finalized captures from the consumed traversal.
    pub(super) fn finish(self) -> FxHashMap<ExprId, Vec<SymbolId>> {
        self.by_lambda
    }
}
