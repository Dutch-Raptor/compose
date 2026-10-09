//! Interned semantic types used by both persistent IR levels.

use crate::{BinderIndex, BinderOwnerId, NominalDeclarationId, TypeId};
use ecow::{EcoString, EcoVec};
use serde::{Deserialize, Serialize};

/// Argument-matching behavior retained after static call normalization.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum ParameterMode {
    /// One argument occupies this declared slot.
    Positional,
    /// The slot receives the explicitly packed variadic values.
    Variadic,
    /// The slot may be populated by its declaration's default region.
    OptionalNamed,
}

/// One parameter in an interned structural function type.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct FunctionParameter {
    /// Optional authored name used by diagnostics and textual IR.
    pub name: Option<EcoString>,
    /// Semantic type accepted by the normalized slot.
    pub ty: TypeId,
    /// Argument-matching behavior of the declared slot.
    pub mode: ParameterMode,
}

/// One recursively interned semantic type node.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum TypeKind {
    /// Normally completing statement and loop result.
    Unit,
    /// Uninhabited result of an operation that cannot complete normally.
    Never,
    /// Core boolean type.
    Bool,
    /// Core integer type.
    Int,
    /// Core string type.
    String,
    /// Rigid generic binder owned by a generic HIR declaration.
    Parameter {
        /// Program-local identity of the declaration that owns this binder.
        owner: BinderOwnerId,
        /// Stable binder position within its owning declaration.
        index: BinderIndex,
        /// Authored name used only for presentation.
        name: EcoString,
    },
    /// Nominal type applied to semantic arguments.
    Nominal {
        /// Compiler identity encoded independently of display spelling.
        declaration: NominalDeclarationId,
        /// Human-readable declaration name.
        name: EcoString,
        /// Type arguments in declaration order.
        arguments: EcoVec<TypeId>,
    },
    /// Structural callable type after parameter-slot normalization.
    Function {
        /// Parameters in declared slot order.
        parameters: EcoVec<FunctionParameter>,
        /// Result supplied by normal completion.
        result: TypeId,
    },
}

/// Program-local interning table for semantic types.
///
/// IDs remain stable for the lifetime of the table. Deserialized tables must be
/// verified before use because serialization has no cross-version guarantee.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct TypeTable {
    entries: EcoVec<TypeKind>,
}

impl TypeTable {
    /// Interns `kind`, returning the existing identity for an equal type node.
    ///
    /// # Panics
    ///
    /// Panics only if one IR contains more than `u32::MAX` distinct type nodes.
    pub fn intern(&mut self, kind: TypeKind) -> TypeId {
        if let Some(index) = self.entries.iter().position(|entry| entry == &kind) {
            return TypeId::from_index(index).expect("an existing type ID fits in u32");
        }
        let id = TypeId::from_index(self.entries.len())
            .expect("one IR cannot contain more than u32::MAX semantic types");
        self.entries.push(kind);
        id
    }

    /// Returns one interned type, or `None` for a foreign/out-of-range identity.
    #[must_use]
    pub fn get(&self, id: TypeId) -> Option<&TypeKind> {
        self.entries.get(id.index())
    }

    /// Iterates over all types in stable identity order.
    pub fn iter(&self) -> impl ExactSizeIterator<Item = (TypeId, &TypeKind)> {
        self.entries.iter().enumerate().map(|(index, kind)| {
            (
                TypeId::from_index(index).expect("table indices are representable"),
                kind,
            )
        })
    }

    /// Returns the number of interned type nodes.
    #[must_use]
    pub const fn len(&self) -> usize {
        self.entries.len()
    }

    /// Returns whether no type has been interned.
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }
}
