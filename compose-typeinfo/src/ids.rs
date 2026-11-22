//! Role-specific wrappers around stable semantic declaration identities.
//!
//! Keep [`SymbolId`] at generic lookup boundaries and convert it to [`FunctionId`],
//! [`FieldId`], or [`TypeParameterId`] only after validating the declaration role.
//! The wrappers prevent tables for different declaration kinds from being joined
//! accidentally.

use std::num::NonZeroU64;

use compose_utils::id::AtomicIdAllocator;

compose_utils::define_dense_id! {
    /// Position of a field within its class layout.
    #[derive(serde::Serialize, serde::Deserialize)]
    pub struct FieldSlot;
}

compose_utils::define_dense_id! {
    /// Identity of a coherent interface implementation in a checked program.
    #[derive(serde::Serialize, serde::Deserialize)]
    pub struct ImplementationId;
}

compose_utils::define_dense_id! {
    /// Position of a callable within an interface's complete declaration surface.
    #[derive(serde::Serialize, serde::Deserialize)]
    pub struct InterfaceMethodSlot;
}

compose_utils::define_dense_id! {
    /// Position of an evidence parameter within its generic declaration.
    #[derive(serde::Serialize, serde::Deserialize)]
    pub struct EvidenceParameterSlot;
}

compose_utils::define_dense_id! {
    /// Position of a callable parameter within its signature.
    #[derive(serde::Serialize, serde::Deserialize)]
    pub struct FunctionParameterSlot;
}

compose_utils::define_dense_id! {
    /// Position of a generic binder within its declaration.
    pub struct TypeParameterSlot;
}

compose_utils::define_dense_id! {
    /// Position of an argument within a nominal type application.
    pub struct TypeArgumentSlot;
}

compose_utils::define_id! {
    /// A unique identifier for a resolved source symbol.
    ///
    /// This lives below both `compose-resolve` and `compose-library` so type
    /// metadata can distinguish source-resolved names from std/runtime names.
    pub struct SymbolId;
}

/// The identity of a named function, method, or native callable declaration.
///
/// ```compile_fail
/// use compose_typeinfo::{FieldId, FunctionId, SymbolId};
/// let mut signatures = std::collections::BTreeMap::<FunctionId, ()>::new();
/// let field = FieldId::from_symbol(SymbolId::new(1).unwrap());
/// signatures.insert(field, ());
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct FunctionId(SymbolId);

impl FunctionId {
    /// Retain a symbol identity after establishing that it denotes a callable.
    /// Prefer the resolver's checked conversion when a symbol table is available.
    #[must_use]
    pub const fn from_symbol(symbol: SymbolId) -> Self {
        Self(symbol)
    }

    /// The identity used by mixed symbol tables and resolution.
    #[must_use]
    pub const fn symbol(self) -> SymbolId {
        self.0
    }
}

/// The identity of a declared class field.
///
/// ```compile_fail
/// use compose_typeinfo::{FieldId, FunctionId, SymbolId};
/// let mut fields = std::collections::BTreeMap::<FieldId, ()>::new();
/// let function = FunctionId::from_symbol(SymbolId::new(1).unwrap());
/// fields.insert(function, ());
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct FieldId(SymbolId);

impl FieldId {
    /// Retain a symbol identity after establishing that it denotes a field.
    /// Prefer the resolver's checked conversion when a symbol table is available.
    #[must_use]
    pub const fn from_symbol(symbol: SymbolId) -> Self {
        Self(symbol)
    }

    /// The identity used by mixed symbol tables and resolution.
    #[must_use]
    pub const fn symbol(self) -> SymbolId {
        self.0
    }
}

/// The identity of an associated type member declared by an interface.
///
/// One declaration has one identity across every application of its interface and
/// every implementation; the interface's arguments and implementing type are not part of it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct AssociatedTypeId(SymbolId);

impl AssociatedTypeId {
    /// Retain a symbol identity after establishing that it denotes an associated type.
    /// Prefer the resolver's checked conversion when a symbol table is available.
    #[must_use]
    pub const fn from_symbol(symbol: SymbolId) -> Self {
        Self(symbol)
    }

    /// Allocate an identity for a native declaration, disjoint from resolver-local symbols.
    #[must_use]
    pub fn fresh() -> Self {
        Self(SymbolId::fresh())
    }

    /// The identity used by mixed symbol tables and resolution.
    #[must_use]
    pub const fn symbol(self) -> SymbolId {
        self.0
    }
}

/// The identity of a generic type binder, including an interface's `Self` binder.
///
/// Type substitutions accept these identities rather than arbitrary resolved symbols.
///
/// ```compile_fail
/// use compose_typeinfo::{SymbolId, TypeExpr};
/// use compose_typeinfo::semantic::DeclaredType;
/// let symbol = SymbolId::new(1).unwrap();
/// let parameter: DeclaredType = TypeExpr::Param(symbol);
/// ```
///
/// ```compile_fail
/// use compose_typeinfo::{SymbolId, TypeParameterId};
/// use compose_typeinfo::semantic::DeclaredType;
/// let mut substitutions = std::collections::BTreeMap::<TypeParameterId, DeclaredType>::new();
/// substitutions.insert(SymbolId::new(1).unwrap(), DeclaredType::Int);
/// ```
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Ord, PartialOrd)]
pub struct TypeParameterId(SymbolId);

impl TypeParameterId {
    /// Retain a resolved symbol's identity after identifying it as a type binder.
    ///
    /// The caller must establish the symbol's role from its declaration or generic
    /// scope. A `SymbolId` itself contains no information about that role.
    #[must_use]
    pub const fn from_symbol(symbol: SymbolId) -> Self {
        Self(symbol)
    }

    /// Allocate a synthetic binder using the shared fresh-symbol allocator.
    #[must_use]
    pub fn fresh() -> Self {
        Self(SymbolId::fresh())
    }

    /// The underlying identity used for resolution and diagnostic name lookup.
    #[must_use]
    pub const fn symbol(self) -> SymbolId {
        self.0
    }
}

impl SymbolId {
    /// Fresh binder for a native declaration, disjoint from resolver-local symbols.
    pub fn fresh() -> Self {
        static IDS: AtomicIdAllocator<SymbolId> = AtomicIdAllocator::starting_at(1 << 63);
        IDS.allocate()
    }
    /// Wraps a non-zero integer as a source symbol identity.
    ///
    /// Returns `None` for zero. Callers are responsible for uniqueness within
    /// the symbol table that will consume the ID.
    pub fn new(id: u64) -> Option<Self> {
        NonZeroU64::new(id).map(Self)
    }
}

#[cfg(test)]
mod tests {
    use super::{EvidenceParameterSlot, FieldSlot, ImplementationId, SymbolId, TypeParameterId};

    #[test]
    fn field_slots_preserve_layout_positions() {
        let slot = FieldSlot::from_index(2);
        assert_eq!(slot.index(), 2);
    }

    #[test]
    fn evidence_positions_have_distinct_roles() {
        let implementation = ImplementationId::from_index(1);
        let parameter = EvidenceParameterSlot::from_index(1);
        assert_eq!(implementation.index(), parameter.index());
    }

    #[test]
    fn resolved_parameter_retains_symbol_identity() {
        let symbol = SymbolId::new(1).expect("fixture symbol");
        let parameter = TypeParameterId::from_symbol(symbol);
        assert_eq!(parameter.symbol(), symbol);
        assert_eq!(parameter, TypeParameterId::from_symbol(symbol));
    }

    #[test]
    fn synthetic_parameters_share_the_fresh_symbol_allocator() {
        let parameter = TypeParameterId::fresh();
        let symbol = SymbolId::fresh();
        let other = TypeParameterId::fresh();
        assert_ne!(parameter.symbol(), symbol);
        assert_ne!(other.symbol(), symbol);
        assert_ne!(parameter, other);
    }
}
