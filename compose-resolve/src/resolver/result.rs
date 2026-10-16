//! Read-only name, scope, capture, and namespace facts from a completed traversal.

use super::{
    ExprId, FxHashMap, Module, NameResolver, ProgramResolution, Scope, Sink, SymbolId, SymbolTable,
    SymbolUsage, UnresolvedSymbol,
};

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
    program: Option<ProgramResolution>,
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
    lambda_captures: FxHashMap<ExprId, Vec<SymbolId>>,
}

impl ResolutionResult {
    /// Returns the completed program without allowing mutation.
    #[must_use]
    pub const fn program(&self) -> &Option<ProgramResolution> {
        &self.program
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
            lexical: ScopeFacts {
                modules,
                scopes: resolver.scopes.completed(),
                lambda_captures: resolver.captures.finish(),
            },
            sink: resolver.sink,
        }
    }
}
