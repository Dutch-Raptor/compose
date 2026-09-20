//! Dense, body-owned storage. Only this module knows how IDs encode offsets.

use std::marker::PhantomData;
use std::ops::{Index, IndexMut};
use std::sync::atomic::{AtomicU64, Ordering};

/// Identity of one inference session; never used to order source requirements.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct SessionId(u64);

impl Default for SessionId {
    fn default() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        Self(NEXT.fetch_add(1, Ordering::Relaxed))
    }
}

/// Internal contract between opaque IDs and their dense storage.
pub(crate) trait StoreId: Copy {
    fn from_offset(session: SessionId, offset: usize) -> Self;
    fn offset(self, session: SessionId) -> usize;
}

macro_rules! store_id {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
        $visibility struct $name {
            session: SessionId,
            offset: usize,
        }

        impl StoreId for $name {
            fn from_offset(session: SessionId, offset: usize) -> Self {
                Self { session, offset }
            }

            fn offset(self, session: SessionId) -> usize {
                assert_eq!(self.session, session, "ID belongs to a different body");
                self.offset
            }
        }
    };
}

store_id! {
    /// Opaque identity of an inference variable within its owning body.
    /// Obtain one through [`crate::TypeResolver::fresh`], never by numeric conversion.
    pub struct TyVarId;
}

store_id! {
    /// Identity of one diagnostic, qualified by its owning inference/file session.
    /// Follow causes in [`crate::Diagnostics`] or the file-wide diagnostic table.
    pub struct DiagnosticId;
}

store_id! {
    /// An origin's identity and insertion order within one body.
    /// Ordering these IDs preserves semantic precedence, independent of expression IDs.
    pub(crate) struct OriginId;
}

/// Append-only storage indexed by a specific ID type, with ownership validation.
/// Cloning preserves identities so the solver can restore transactional snapshots.
#[derive(Debug, Clone)]
pub(crate) struct IdStore<I, T> {
    session: SessionId,
    values: Vec<T>,
    id: PhantomData<I>,
}

impl<I: StoreId, T> IdStore<I, T> {
    pub(crate) const fn new(session: SessionId) -> Self {
        Self {
            session,
            values: Vec::new(),
            id: PhantomData,
        }
    }

    /// ID that the next insertion will receive. It is not valid for lookup yet.
    pub(crate) fn next_id(&self) -> I {
        I::from_offset(self.session, self.values.len())
    }

    pub(crate) fn push(&mut self, value: T) -> I {
        let id = self.next_id();
        self.values.push(value);
        id
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (I, &T)> {
        self.values
            .iter()
            .enumerate()
            .map(|(offset, value)| (I::from_offset(self.session, offset), value))
    }

    pub(crate) fn as_slice(&self) -> &[T] {
        &self.values
    }

    /// Check a token's body without exposing its numeric representation.
    pub(crate) fn validate(&self, id: I) {
        let _ = &self[id];
    }
}

impl<I: StoreId, T> Index<I> for IdStore<I, T> {
    type Output = T;

    fn index(&self, id: I) -> &Self::Output {
        &self.values[id.offset(self.session)]
    }
}

impl<I: StoreId, T> IndexMut<I> for IdStore<I, T> {
    fn index_mut(&mut self, id: I) -> &mut Self::Output {
        &mut self.values[id.offset(self.session)]
    }
}
