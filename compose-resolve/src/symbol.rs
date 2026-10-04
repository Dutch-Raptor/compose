use crate::ExprId;
use crate::module::ModuleId;
use crate::scope::ScopeSource;
use compose_typeinfo::{FieldId, FunctionId, SymbolId, TypeParameterId};
use ecow::EcoString;
use fxhash::FxHashMap;
use std::fmt::Display;

#[derive(Debug, Clone)]
pub struct SymbolTable {
    symbols: FxHashMap<SymbolId, Symbol>,
}

// Only validated lookup projections construct these views.
macro_rules! symbol_view {
    ($view:ident, $id:ident, $description:literal) => {
        #[doc = $description]
        #[derive(Debug, Clone, Copy)]
        pub struct $view<'a> {
            symbol: &'a Symbol,
        }

        impl<'a> $view<'a> {
            /// The identity with this view's validated role.
            pub fn id(self) -> $id {
                $id::from_symbol(self.symbol.symbol_id)
            }

            /// Shared resolver metadata, borrowed for the lifetime of the table.
            pub fn metadata(self) -> &'a Symbol {
                self.symbol
            }
        }

        impl AsRef<Symbol> for $view<'_> {
            fn as_ref(&self) -> &Symbol {
                self.symbol
            }
        }
    };
}

symbol_view!(
    FunctionSymbol,
    FunctionId,
    "Validated resolver metadata for a function or method."
);
symbol_view!(
    FieldSymbol,
    FieldId,
    "Validated resolver metadata for a class field."
);
symbol_view!(
    TypeParameterSymbol,
    TypeParameterId,
    "Validated resolver metadata for a generic or interface Self binder."
);

/// A symbol identity with the role required by its consumer.
///
/// Plain `SymbolId` keys allow every role. Specialized identities validate their
/// role against resolver-owned metadata when the table is queried.
///
/// ```compile_fail
/// use compose_resolve::symbol::{FunctionSymbol, SymbolTable};
/// use compose_typeinfo::{FieldId, SymbolId};
/// fn use_function(_: FunctionSymbol<'_>) {}
/// let table = SymbolTable::new();
/// let field = FieldId::from_symbol(SymbolId::new(1).unwrap());
/// use_function(table.get(field).unwrap());
/// ```
pub trait SymbolKey: Copy {
    /// The validated symbol view returned for this kind of identity.
    type Output<'a>: AsRef<Symbol>;

    /// The identity indexing the shared symbol table.
    fn symbol(self) -> SymbolId;
    /// Validate the role and produce its borrowed view.
    fn project(symbol: &Symbol) -> Option<Self::Output<'_>>;
}

impl<K: SymbolKey> SymbolKey for &K {
    type Output<'a> = K::Output<'a>;
    fn symbol(self) -> SymbolId {
        (*self).symbol()
    }

    fn project(symbol: &Symbol) -> Option<Self::Output<'_>> {
        K::project(symbol)
    }
}

impl SymbolKey for SymbolId {
    type Output<'a> = &'a Symbol;
    fn symbol(self) -> SymbolId {
        self
    }

    fn project(symbol: &Symbol) -> Option<Self::Output<'_>> {
        Some(symbol)
    }
}

impl SymbolKey for TypeParameterId {
    type Output<'a> = TypeParameterSymbol<'a>;
    fn symbol(self) -> SymbolId {
        TypeParameterId::symbol(self)
    }

    fn project(symbol: &Symbol) -> Option<Self::Output<'_>> {
        (symbol.symbol_kind == SymbolKind::Type && symbol.type_parameter)
            .then_some(TypeParameterSymbol { symbol })
    }
}

impl SymbolKey for FunctionId {
    type Output<'a> = FunctionSymbol<'a>;
    fn symbol(self) -> SymbolId {
        FunctionId::symbol(self)
    }

    fn project(symbol: &Symbol) -> Option<Self::Output<'_>> {
        (symbol.symbol_kind == SymbolKind::Function).then_some(FunctionSymbol { symbol })
    }
}

impl SymbolKey for FieldId {
    type Output<'a> = FieldSymbol<'a>;
    fn symbol(self) -> SymbolId {
        FieldId::symbol(self)
    }

    fn project(symbol: &Symbol) -> Option<Self::Output<'_>> {
        (symbol.symbol_kind == SymbolKind::Field).then_some(FieldSymbol { symbol })
    }
}

impl SymbolTable {
    pub fn new() -> Self {
        Self {
            symbols: FxHashMap::default(),
        }
    }

    /// Look up the original binding, rejecting a specialized key of the wrong role.
    pub fn get<K: SymbolKey>(&self, key: K) -> Option<K::Output<'_>> {
        self.symbols.get(&key.symbol()).and_then(K::project)
    }

    /// Establish that a resolved symbol can be used as a type binder.
    pub fn type_parameter_id(&self, symbol: SymbolId) -> Option<TypeParameterId> {
        let parameter = TypeParameterId::from_symbol(symbol);
        self.get(parameter).map(|_| parameter)
    }

    /// Establish that a resolved binding denotes a function or method.
    pub fn function_id(&self, symbol: SymbolId) -> Option<FunctionId> {
        let function = FunctionId::from_symbol(symbol);
        self.get(function).map(|_| function)
    }

    /// Establish that a resolved binding denotes a class field.
    pub fn field_id(&self, symbol: SymbolId) -> Option<FieldId> {
        let field = FieldId::from_symbol(symbol);
        self.get(field).map(|_| field)
    }

    /// Follow alias bindings while preserving their resolved source identity.
    pub fn canonical(&self, mut id: SymbolId) -> SymbolId {
        for _ in 0..self.symbols.len() {
            match self.get(id).and_then(|symbol| symbol.alias_of) {
                Some(target) => id = target,
                None => return id,
            }
        }
        id
    }

    pub(crate) fn get_mut<K: SymbolKey>(&mut self, key: K) -> Option<&mut Symbol> {
        self.symbols
            .get_mut(&key.symbol())
            .filter(|symbol| K::project(symbol).is_some())
    }

    pub fn insert(&mut self, symbol: Symbol) -> &mut Symbol {
        self.symbols.entry(symbol.symbol_id).or_insert(symbol)
    }

    pub fn iter(&self) -> impl Iterator<Item = (&SymbolId, &Symbol)> {
        self.symbols.iter()
    }
}

#[derive(Debug, Clone)]
pub struct Symbol {
    pub name: EcoString,
    /// Documentation comments attached to this symbol's declaration.
    pub documentation: Option<EcoString>,
    pub symbol_id: SymbolId,
    pub module_id: ModuleId,
    /// The expression Id of the expression that declared this symbol
    pub symbol_origin: SymbolOrigin,
    /// Immediate target binding; chains preserve each explicit import alias.
    pub alias_of: Option<SymbolId>,
    /// Resolver-owned definition destination, independent of declaration syntax.
    pub definition_location: Option<(compose_syntax::FileId, std::ops::Range<usize>)>,
    pub symbol_kind: SymbolKind,
    /// A type symbol may also serve as its interface's `Self` binder.
    type_parameter: bool,
}

impl AsRef<Symbol> for Symbol {
    fn as_ref(&self) -> &Symbol {
        self
    }
}

impl Symbol {
    pub fn new(
        name: EcoString,
        symbol_id: SymbolId,
        module_id: ModuleId,
        symbol_origin: SymbolOrigin,
    ) -> Self {
        Self {
            name,
            documentation: None,
            symbol_id,
            module_id,
            symbol_origin,
            alias_of: None,
            definition_location: None,
            symbol_kind: SymbolKind::Local,
            type_parameter: false,
        }
    }

    pub fn alias_of(&mut self, alias_of: SymbolId) -> &mut Self {
        self.alias_of = Some(alias_of);
        self
    }

    pub fn with_origin(&mut self, symbol_origin: SymbolOrigin) -> &mut Self {
        self.symbol_origin = symbol_origin;
        self
    }

    pub fn with_kind(&mut self, symbol_kind: SymbolKind) -> &mut Self {
        self.symbol_kind = symbol_kind;
        self.type_parameter = false;
        self
    }

    /// Mark a generic declaration, or an interface symbol also used as `Self`.
    pub(crate) fn with_type_parameter(&mut self) -> &mut Self {
        self.symbol_kind = SymbolKind::Type;
        self.type_parameter = true;
        self
    }

    pub fn with_documentation(&mut self, documentation: Option<EcoString>) -> &mut Self {
        self.documentation = documentation;
        self
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolOrigin {
    Local(ExprId),
    Static(ExprId),
    Capture {
        capture_decl: ExprId,
        source: SymbolId,
    },
    Param(ExprId),
    Flow(ExprId),
    Import(ExprId),
    Glob(ExprId),
    Implicit,
}

impl SymbolOrigin {
    pub fn should_capture(&self) -> bool {
        matches!(
            self,
            SymbolOrigin::Local(_)
                | SymbolOrigin::Capture { .. }
                | SymbolOrigin::Param(_)
                | SymbolOrigin::Flow(_)
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolKind {
    Local,
    Param,
    Function,
    Field,
    Type,
    Module,
    Static,
}

impl Display for SymbolKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SymbolKind::Local => write!(f, "local variable"),
            SymbolKind::Param => write!(f, "parameter"),
            SymbolKind::Function => write!(f, "function"),
            SymbolKind::Field => write!(f, "field"),
            SymbolKind::Type => write!(f, "type"),
            SymbolKind::Module => write!(f, "module"),
            SymbolKind::Static => write!(f, "static variable"),
        }
    }
}

impl SymbolOrigin {
    pub fn expr_id(&self) -> Option<ExprId> {
        match self {
            SymbolOrigin::Capture { capture_decl, .. } => Some(*capture_decl),
            SymbolOrigin::Param(expr_id) => Some(*expr_id),
            SymbolOrigin::Local(expr_id) => Some(*expr_id),
            SymbolOrigin::Static(expr_id) => Some(*expr_id),
            SymbolOrigin::Flow(expr_id) => Some(*expr_id),
            SymbolOrigin::Import(expr_id) => Some(*expr_id),
            SymbolOrigin::Glob(expr_id) => Some(*expr_id),
            SymbolOrigin::Implicit => None,
        }
    }
}

#[derive(Debug, Clone)]
pub struct SymbolUsage {
    pub symbol_id: SymbolId,
    pub expr_id: ExprId,
}

#[derive(Debug, Clone)]
pub struct UnresolvedSymbol {
    pub name: EcoString,
    pub expr_id: ExprId,
    pub scope: ScopeSource,
    pub expected_kind: Option<SymbolKind>,
}

impl UnresolvedSymbol {
    pub fn new(name: EcoString, expr_id: ExprId, scope_source: ScopeSource) -> Self {
        Self {
            name,
            expr_id,
            expected_kind: None,
            scope: scope_source,
        }
    }

    pub fn with_expected_kind(&mut self, expected_kind: SymbolKind) -> &mut Self {
        self.expected_kind = Some(expected_kind);
        self
    }
}

impl compose_typeinfo::SymbolNames for SymbolTable {
    fn symbol_name(&self, id: TypeParameterId) -> Option<&str> {
        self.get(id).map(|s| s.metadata().name.as_str())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn symbol(kind: SymbolKind) -> Symbol {
        let mut symbol = Symbol::new(
            "fixture".into(),
            SymbolId::new(1).expect("fixture symbol"),
            std::num::NonZeroU64::new(1).expect("fixture module").into(),
            SymbolOrigin::Implicit,
        );
        symbol.with_kind(kind);
        symbol
    }

    #[test]
    fn specialized_lookup_rejects_every_non_binder_role() {
        for kind in [
            SymbolKind::Local,
            SymbolKind::Param,
            SymbolKind::Function,
            SymbolKind::Field,
            SymbolKind::Type,
            SymbolKind::Module,
            SymbolKind::Static,
        ] {
            let symbol = symbol(kind);
            let id = symbol.symbol_id;
            let mut table = SymbolTable::new();
            table.insert(symbol);
            assert!(table.get(id).is_some());
            assert!(table.get(TypeParameterId::from_symbol(id)).is_none());
            assert!(table.get_mut(TypeParameterId::from_symbol(id)).is_none());
            assert!(table.type_parameter_id(id).is_none());
        }
    }

    #[test]
    fn specialized_lookup_accepts_binders_and_rejects_missing_ids() {
        let mut symbol = symbol(SymbolKind::Type);
        symbol.with_type_parameter();
        let id = symbol.symbol_id;
        let mut table = SymbolTable::new();
        table.insert(symbol);
        let parameter = table.type_parameter_id(id).expect("registered binder");
        assert_eq!(table.get(parameter).map(|s| s.id().symbol()), Some(id));
        assert!(table.get_mut(parameter).is_some());
        let missing = SymbolId::new(2).expect("missing fixture symbol");
        assert!(table.get(TypeParameterId::from_symbol(missing)).is_none());
        assert!(table.type_parameter_id(missing).is_none());
        assert_eq!(
            compose_typeinfo::SymbolNames::symbol_name(&table, parameter),
            Some("fixture"),
        );
    }

    #[test]
    fn function_and_field_keys_accept_only_their_own_roles() {
        for kind in [
            SymbolKind::Local,
            SymbolKind::Param,
            SymbolKind::Function,
            SymbolKind::Field,
            SymbolKind::Type,
            SymbolKind::Module,
            SymbolKind::Static,
        ] {
            let symbol = symbol(kind);
            let id = symbol.symbol_id;
            let mut table = SymbolTable::new();
            table.insert(symbol);
            let function = FunctionId::from_symbol(id);
            let field = FieldId::from_symbol(id);
            assert_eq!(table.get(function).is_some(), kind == SymbolKind::Function);
            assert_eq!(table.get(field).is_some(), kind == SymbolKind::Field);
            assert_eq!(
                table.get_mut(function).is_some(),
                kind == SymbolKind::Function
            );
            assert_eq!(table.get_mut(field).is_some(), kind == SymbolKind::Field);
            assert_eq!(
                table.function_id(id).is_some(),
                kind == SymbolKind::Function
            );
            assert_eq!(table.field_id(id).is_some(), kind == SymbolKind::Field);
        }
        let table = SymbolTable::new();
        let missing = SymbolId::new(1).expect("missing symbol");
        assert!(table.function_id(missing).is_none());
        assert!(table.field_id(missing).is_none());
    }

    #[test]
    fn function_alias_lookup_preserves_binding_and_canonical_identities() {
        let function = symbol(SymbolKind::Function);
        let target = function.symbol_id;
        let mut alias = function.clone();
        alias.symbol_id = SymbolId::new(2).expect("alias symbol");
        alias.alias_of(target);
        let alias_id = alias.symbol_id;
        let mut table = SymbolTable::new();
        table.insert(function);
        table.insert(alias);
        let alias_function = table.function_id(alias_id).expect("function alias");
        assert_eq!(
            table.get(alias_function).map(|s| s.id().symbol()),
            Some(alias_id)
        );
        let canonical = table.canonical(alias_function.symbol());
        assert_eq!(canonical, target);
        assert_eq!(
            table.function_id(canonical).map(FunctionId::symbol),
            Some(target)
        );
        assert!(table.field_id(alias_id).is_none());
    }

    #[test]
    fn lookup_returns_distinct_views_with_borrowed_metadata() {
        let mut table = SymbolTable::new();
        let function = symbol(SymbolKind::Function);
        let function_id = FunctionId::from_symbol(function.symbol_id);
        table.insert(function);
        let mut field = symbol(SymbolKind::Field);
        field.symbol_id = SymbolId::new(2).expect("field symbol");
        let field_id = FieldId::from_symbol(field.symbol_id);
        table.insert(field);
        let function: FunctionSymbol<'_> = table.get(function_id).expect("function view");
        let field: FieldSymbol<'_> = table.get(field_id).expect("field view");
        assert_eq!(function.id(), function_id);
        assert_eq!(field.id(), field_id);
        assert_eq!(function.metadata().symbol_kind, SymbolKind::Function);
        assert_eq!(field.metadata().symbol_kind, SymbolKind::Field);
        assert!(std::ptr::eq(
            function.metadata(),
            table.get(function_id.symbol()).expect("shared metadata"),
        ));
    }
}
