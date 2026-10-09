//! Definition and allocation of role-specific typed identifiers.
//!
//! Use [`crate::define_dense_id`] for identities that index owned dense storage.
//! For opaque identities, implement [`Id`] on a role-specific wrapper and use
//! [`IdStore`] for allocation or [`IdRegistry`] to associate semantic keys with
//! stable IDs. Keep allocator clones out of the same identity domain because each
//! clone continues from the same sequence position.

use std::num::NonZeroU64;

/// Defines a role-specific identifier backed by a zero-based `u32` index.
///
/// The generated type exposes checked construction from `usize` and conversion
/// back to `usize` for indexing its owning dense storage.
#[macro_export]
macro_rules! define_dense_id {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
        $visibility struct $name(u32);

        impl $name {
            /// Creates an identity from its zero-based storage index.
            ///
            /// Returns `None` when the index cannot be represented by this identity.
            #[must_use]
            $visibility fn from_index(index: usize) -> Option<Self> {
                u32::try_from(index).ok().map(Self)
            }

            /// Returns the zero-based index into the identity's owning storage.
            #[must_use]
            $visibility const fn index(self) -> usize {
                self.0 as usize
            }
        }
    };
}

/// Identifier constructible from the shared non-zero representation.
pub trait Id {
    /// Wraps a newly allocated non-zero integer.
    fn from_nonzero_u64(id: NonZeroU64) -> Self;
}

impl<T: From<NonZeroU64>> Id for T {
    fn from_nonzero_u64(id: NonZeroU64) -> Self {
        id.into()
    }
}

#[derive(Debug, Clone)]
/// Monotonic allocator for one identifier type.
///
/// Cloning a store clones its current sequence position; the two stores then
/// allocate overlapping IDs and must not be used in the same identity domain.
pub struct IdStore<I: Id> {
    values: NonZeroU64,
    phantom: std::marker::PhantomData<I>,
}

impl<I: Id> IdStore<I> {
    /// Creates a store whose first allocated identifier is one.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            values: NonZeroU64::MIN,
            phantom: std::marker::PhantomData,
        }
    }

    /// Returns the current identifier and advances the store.
    ///
    /// At `u64::MAX` the saturating counter can no longer advance, so subsequent
    /// calls return the same identifier.
    pub fn allocate(&mut self) -> I {
        let id = self.values;
        self.values = self.values.saturating_add(1);
        I::from_nonzero_u64(id)
    }

    /// Returns the current identifier and advances the store.
    #[allow(
        clippy::should_implement_trait,
        reason = "retained as the established typed-ID allocator interface"
    )]
    pub fn next(&mut self) -> I {
        self.allocate()
    }

    /// Returns the identifier that [`Self::allocate`] would currently allocate,
    /// without advancing the store.
    #[must_use]
    pub fn current(&self) -> I {
        I::from_nonzero_u64(self.values)
    }
}

impl<I: Id> Default for IdStore<I> {
    fn default() -> Self {
        Self::new()
    }
}

/// Stable association between semantic keys and allocated typed identifiers.
///
/// Repeatedly interning an equal key returns the same identifier. New keys
/// receive identifiers from this registry's private allocation domain.
#[derive(Debug)]
pub struct IdRegistry<K, I: Id> {
    entries: std::collections::HashMap<K, I>,
    ids: IdStore<I>,
}

impl<K, I> IdRegistry<K, I>
where
    K: Eq + std::hash::Hash,
    I: Id + Copy,
{
    /// Creates an empty registry with a fresh allocation domain.
    #[must_use]
    pub fn new() -> Self {
        Self {
            entries: std::collections::HashMap::new(),
            ids: IdStore::new(),
        }
    }

    /// Returns the stable identifier associated with `key`, allocating it when absent.
    pub fn intern(&mut self, key: K) -> I {
        match self.entries.entry(key) {
            std::collections::hash_map::Entry::Occupied(entry) => *entry.get(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                let id = self.ids.allocate();
                entry.insert(id);
                id
            }
        }
    }
}

impl<K, I> Default for IdRegistry<K, I>
where
    K: Eq + std::hash::Hash,
    I: Id + Copy,
{
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::IdRegistry;
    use std::num::NonZeroU64;

    crate::define_dense_id! {
        struct DenseTestId;
    }

    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    struct TestId(NonZeroU64);

    impl From<NonZeroU64> for TestId {
        fn from(value: NonZeroU64) -> Self {
            Self(value)
        }
    }

    #[test]
    fn registry_reuses_keys_and_separates_distinct_keys() {
        let mut registry: IdRegistry<_, TestId> = IdRegistry::new();

        let first = registry.intern("first");
        let repeated = registry.intern("first");
        let second = registry.intern("second");

        assert_eq!(first, repeated);
        assert_ne!(first, second);
    }

    #[test]
    fn dense_id_checks_and_recovers_storage_indices() {
        let id = DenseTestId::from_index(12).expect("fixture index is representable");

        assert_eq!(id.index(), 12);
        assert!(DenseTestId::from_index(u32::MAX as usize + 1).is_none());
    }
}
