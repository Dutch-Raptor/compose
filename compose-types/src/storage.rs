//! Dense, body-owned storage backed by shared store-qualified identifiers.

pub(crate) use compose_utils::id::ScopedIdStore as IdStore;

compose_utils::define_scoped_id! {
    /// Opaque identity of an inference variable within its owning body.
    /// Obtain one through [`crate::TypeResolver::fresh`], never by numeric conversion.
    pub struct TyVarId;
}

compose_utils::define_scoped_id! {
    /// Identity of one diagnostic, qualified by its owning inference/file session.
    /// Follow causes in [`crate::Diagnostics`] or the file-wide diagnostic table.
    pub struct DiagnosticId;
}

compose_utils::define_scoped_id! {
    /// An origin's identity and insertion order within one body.
    /// Ordering these IDs preserves semantic precedence, independent of expression IDs.
    pub(crate) struct OriginId;
}
