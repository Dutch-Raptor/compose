//! Nominal names whose identity is distinct from their display spelling.
//!
//! Allocate a [`TypeName`] once for each declaration and clone it for every
//! reference. Use [`Name::source`] for resolver-owned declarations and
//! [`Name::std`] for stable library exports; equal display text does not make two
//! independently allocated source types equal.

use crate::SymbolId;
use compose_utils::id::AtomicIdAllocator;
use ecow::EcoString;
use std::fmt;
use std::num::NonZeroU64;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct TypeIdentity(NonZeroU64);

impl From<NonZeroU64> for TypeIdentity {
    fn from(value: NonZeroU64) -> Self {
        Self(value)
    }
}

impl TypeIdentity {
    fn fresh() -> Self {
        static IDS: AtomicIdAllocator<TypeIdentity> = AtomicIdAllocator::new();
        IDS.allocate()
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
/// Namespace-aware spelling of a semantic declaration.
pub enum Name {
    /// A name introduced by the resolver for user/source code.
    Source(SymbolId),
    /// A stable name owned by the standard library/runtime surface.
    Std(EcoString),
}

impl Name {
    /// Creates a name whose identity comes from a resolved source symbol.
    #[must_use]
    pub const fn source(symbol: SymbolId) -> Self {
        Self::Source(symbol)
    }

    /// Creates a stable library/runtime spelling.
    pub fn std(name: impl Into<EcoString>) -> Self {
        Self::Std(name.into())
    }
}

impl fmt::Display for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Source(symbol) => write!(f, "{symbol:?}"),
            Self::Std(name) => write!(f, "{name}"),
        }
    }
}

/// A nominal identity with a display spelling; cloning preserves identity.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TypeName {
    /// Process-local identity, independent of the display name.
    identity: TypeIdentity,
    /// Diagnostic spelling; never used alone to establish type equality.
    name: Name,
}

impl TypeName {
    /// Allocate a fresh identity, even when another type has the same spelling.
    pub fn new(name: impl Into<EcoString>) -> Self {
        Self {
            identity: TypeIdentity::fresh(),
            name: Name::std(name),
        }
    }

    /// Borrow the display name associated with this identity.
    #[must_use]
    pub const fn name(&self) -> &Name {
        &self.name
    }
}

impl fmt::Display for TypeName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.name)
    }
}

/// A resolver-agnostic name for an interface: Add, Eq, Ord, Iterator, etc.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct InterfaceName(Name);

impl InterfaceName {
    /// Construct a standard-library/runtime interface name.
    pub fn new(name: impl Into<EcoString>) -> Self {
        Self::std(name)
    }

    /// Creates an interface name backed by a resolved source symbol.
    #[must_use]
    pub const fn source(symbol: SymbolId) -> Self {
        Self(Name::source(symbol))
    }

    /// Creates an interface name owned by the library/runtime namespace.
    pub fn std(name: impl Into<EcoString>) -> Self {
        Self(Name::std(name))
    }

    /// Borrow the display name associated with this identity.
    #[must_use]
    pub const fn name(&self) -> &Name {
        &self.0
    }
}

impl fmt::Display for InterfaceName {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}
