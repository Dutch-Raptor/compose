//! Resolver-local module namespaces and their stable identities.

use ecow::EcoString;
use std::num::NonZeroU64;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
/// Resolver-local identity of a module namespace.
pub struct ModuleId(NonZeroU64);

impl From<NonZeroU64> for ModuleId {
    fn from(id: NonZeroU64) -> Self {
        Self(id)
    }
}

#[derive(Debug, Clone)]
/// Module namespace visible to name resolution.
pub struct Module {
    /// Source-visible or synthetic module name.
    pub name: EcoString,
    /// Stable identity used by scopes and symbols.
    pub id: ModuleId,
}
