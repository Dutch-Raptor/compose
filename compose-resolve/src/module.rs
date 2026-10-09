//! Resolver-local module namespaces and their stable identities.
//!
//! Resolution allocates one [`crate::module::ModuleId`] per namespace and stores the visible
//! spelling in [`crate::module::Module`]. Other phases use the project graph rather than these
//! resolver-internal namespace records.

use ecow::EcoString;

compose_utils::define_id! {
    /// Resolver-local identity of a module namespace.
    pub struct ModuleId;
}

#[derive(Debug, Clone)]
/// Module namespace visible to name resolution.
pub struct Module {
    /// Source-visible or synthetic module name.
    pub name: EcoString,
    /// Stable identity used by scopes and symbols.
    pub id: ModuleId,
}
