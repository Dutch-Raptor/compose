//! Read-only name, scope, capture, and namespace facts from a completed traversal.

use super::{
    ExprId, ExprIdTable, FxHashMap, Module, ModuleId, NameResolver, ProgramResolution, Scope,
    ScopeSource, Sink, Span, SymbolId, SymbolTable, SymbolUsage, UnresolvedSymbol,
};
use crate::scope::ScopeId;
use compose_syntax::FileId;
use std::cmp::Reverse;
use std::ops::Range;

/// Partial or complete output of one consumed name-resolution traversal.
///
/// Indexes remain readable after errors but cannot be edited independently.
///
/// ```
/// fn inspect(result: &compose_resolve::ResolutionResult) {
///     let _ = result.expr_to_symbol().len();
///     let _ = result.lambda_captures().len();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(result: &mut compose_resolve::ResolutionResult) {
///     result.expr_to_symbol().clear();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(result: &mut compose_resolve::ResolutionResult) {
///     result.lambda_captures().clear();
/// }
/// ```
pub struct ResolutionResult {
    program: ProgramResolution,
    symbols: SymbolFacts,
    lexical: ScopeFacts,
    sink: Sink,
}

/// Binding metadata, expression selections, and source uses from one traversal.
pub(super) struct SymbolFacts {
    symbol_table: SymbolTable,
    usages: Vec<SymbolUsage>,
    unresolved_symbols: Vec<UnresolvedSymbol>,
    expr_to_symbol: FxHashMap<ExprId, SymbolId>,
}

impl SymbolFacts {
    /// Retains the symbol table with all selections and source uses it allocated.
    pub(super) const fn new(
        symbol_table: SymbolTable,
        usages: Vec<SymbolUsage>,
        unresolved_symbols: Vec<UnresolvedSymbol>,
        expr_to_symbol: FxHashMap<ExprId, SymbolId>,
    ) -> Self {
        Self {
            symbol_table,
            usages,
            unresolved_symbols,
            expr_to_symbol,
        }
    }
}

/// Lexical scopes and captures referring to the same resolver-owned modules.
struct ScopeFacts {
    modules: Vec<Module>,
    scopes: Vec<Scope>,
    /// Index of each scope in `scopes`, by identity.
    positions: FxHashMap<ScopeId, usize>,
    /// Source covered by each scope whose syntax has a known location.
    regions: Vec<ScopeRegion>,
    lambda_captures: FxHashMap<ExprId, Vec<SymbolId>>,
}

impl ScopeFacts {
    /// Indexes completed scopes by identity and by the source they cover.
    ///
    /// Expression scopes cover their expression's span; module roots cover the module bodies
    /// recorded during traversal. Scopes without a located span are omitted from position
    /// queries but remain reachable by identity.
    fn new(
        modules: Vec<Module>,
        (scopes, module_regions): (Vec<Scope>, Vec<(Span, ScopeId)>),
        ids: &ExprIdTable,
        lambda_captures: FxHashMap<ExprId, Vec<SymbolId>>,
    ) -> Self {
        let positions = scopes
            .iter()
            .enumerate()
            .map(|(position, scope)| (scope.id(), position))
            .collect();
        let expression_regions = scopes.iter().filter_map(|scope| match scope.source() {
            ScopeSource::Expr { expr, .. } => Some((ids.get_span(*expr)?, scope.id())),
            ScopeSource::ModuleRoot { .. } => None,
        });
        let regions = module_regions
            .into_iter()
            .chain(expression_regions)
            .filter_map(|(span, scope)| ScopeRegion::new(span, scope))
            .collect();
        Self {
            modules,
            scopes,
            positions,
            regions,
            lambda_captures,
        }
    }
}

/// Located source range covered by one scope.
struct ScopeRegion {
    file: FileId,
    range: Range<usize>,
    scope: ScopeId,
}

impl ScopeRegion {
    /// Locates `span` for `scope`, or returns `None` for a span without a file or range.
    fn new(span: Span, scope: ScopeId) -> Option<Self> {
        Some(Self {
            file: span.id()?,
            range: span.range()?,
            scope,
        })
    }

    /// Reports whether this region contains the whole of `range` in `file`.
    fn contains(&self, file: FileId, range: &Range<usize>) -> bool {
        self.file == file && self.range.start <= range.start && range.end <= self.range.end
    }
}

impl ResolutionResult {
    /// Returns the linked program without allowing mutation.
    ///
    /// A standalone source resolves as a one-module program, so every result has one.
    #[must_use]
    pub const fn program(&self) -> &ProgramResolution {
        &self.program
    }

    /// Returns the name downstream phases use to identify `symbol`.
    ///
    /// Aliases name the declaration they refer to. Program declarations are root-qualified,
    /// such as `root::shapes::Point`; other symbols, such as locals, parameters, and library
    /// globals, use their source-visible name. Returns `None` for a symbol this resolution did
    /// not allocate.
    #[must_use]
    pub fn qualified_name(&self, symbol: SymbolId) -> Option<String> {
        let symbol = self.symbol_table().canonical(symbol);
        self.program.qualified_name(symbol).or_else(|| {
            self.symbol_table()
                .get(symbol)
                .map(|symbol| symbol.name.to_string())
        })
    }

    /// Returns the completed modules without allowing mutation.
    #[must_use]
    pub const fn modules(&self) -> &Vec<Module> {
        &self.lexical.modules
    }

    /// Returns the completed symbol table without allowing mutation.
    #[must_use]
    pub const fn symbol_table(&self) -> &SymbolTable {
        &self.symbols.symbol_table
    }

    /// Returns the completed sink without allowing mutation.
    #[must_use]
    pub const fn sink(&self) -> &Sink {
        &self.sink
    }

    /// Returns the completed usages without allowing mutation.
    #[must_use]
    pub const fn usages(&self) -> &Vec<SymbolUsage> {
        &self.symbols.usages
    }

    /// Returns the completed unresolved symbols without allowing mutation.
    #[must_use]
    pub const fn unresolved_symbols(&self) -> &Vec<UnresolvedSymbol> {
        &self.symbols.unresolved_symbols
    }

    /// Returns the completed scopes without allowing mutation.
    #[must_use]
    pub const fn scopes(&self) -> &Vec<Scope> {
        &self.lexical.scopes
    }

    /// Returns the scope with identity `id`, if this resolution created it.
    #[must_use]
    pub fn scope(&self, id: ScopeId) -> Option<&Scope> {
        self.lexical
            .positions
            .get(&id)
            .map(|position| &self.lexical.scopes[*position])
    }

    /// Returns the innermost scope whose source contains all of `span`.
    ///
    /// Expression scopes cover their expression and module roots cover their module body, so
    /// any located span inside a resolved module has a scope. Returns `None` for a span without
    /// a file or range, or one outside every resolved module.
    #[must_use]
    pub fn scope_at(&self, span: Span) -> Option<&Scope> {
        let (file, range) = (span.id()?, span.range()?);
        self.lexical
            .regions
            .iter()
            .filter(|region| region.contains(file, &range))
            // Equal regions belong to nested scopes; later identities are nested deeper.
            .min_by_key(|region| (region.range.len(), Reverse(region.scope)))
            .and_then(|region| self.scope(region.scope))
    }

    /// Iterates `scope` followed by each enclosing scope up to its frame root.
    pub fn scope_chain<'a>(&'a self, scope: &'a Scope) -> impl Iterator<Item = &'a Scope> {
        std::iter::successors(Some(scope), |scope| {
            scope.parent().and_then(|parent| self.scope(parent))
        })
    }

    /// Returns the resolver module containing `span`, as located by [`Self::scope_at`].
    #[must_use]
    pub fn module_at(&self, span: Span) -> Option<ModuleId> {
        self.scope_at(span).map(Scope::module)
    }

    /// Reports whether code at `at` may use `symbol` when that symbol is private.
    ///
    /// A private declaration is visible in its defining module and that module's descendants.
    /// Reports `false` when `symbol` is unknown, when `at` lies outside every resolved module,
    /// or when either module is not part of the linked program, such as library globals.
    #[must_use]
    pub fn private_access_allowed(&self, symbol: SymbolId, at: Span) -> bool {
        let program = &self.program;
        let home = self
            .symbol_table()
            .get(symbol)
            .and_then(|symbol| program.graph_module(symbol.module_id));
        let caller = self
            .module_at(at)
            .and_then(|module| program.graph_module(module));
        caller
            .zip(home)
            .is_some_and(|(caller, home)| program.index().is_descendant(caller, home))
    }

    /// Returns the completed expr to symbol without allowing mutation.
    #[must_use]
    pub const fn expr_to_symbol(&self) -> &FxHashMap<ExprId, SymbolId> {
        &self.symbols.expr_to_symbol
    }

    /// Returns the completed lambda captures without allowing mutation.
    #[must_use]
    pub const fn lambda_captures(&self) -> &FxHashMap<ExprId, Vec<SymbolId>> {
        &self.lexical.lambda_captures
    }

    /// Freezes one traversal's output without retaining an editable resolver.
    pub(super) fn finish(resolver: NameResolver<'_, '_>) -> Self {
        let (modules, program) = resolver.modules.finish();
        Self {
            program,
            symbols: resolver.symbols.finish(),
            lexical: ScopeFacts::new(
                modules,
                resolver.scopes.completed(),
                resolver.expr_id_table,
                resolver.captures.finish(),
            ),
            sink: resolver.sink,
        }
    }
}
