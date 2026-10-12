//! Definition and allocation of role-specific typed identifiers.
//!
//! Use [`crate::define_dense_id`] for identities that index owned dense storage
//! and [`crate::define_id`] for opaque identities. Allocate opaque IDs with
//! [`IdAllocator`] for local allocation, [`AtomicIdAllocator`] for process-wide
//! allocation, or [`IdRegistry`] to associate semantic keys with stable IDs.

use std::num::NonZeroU64;
use std::ops::{Index, IndexMut};
use std::sync::atomic::{AtomicU64, Ordering};

/// Defines a role-specific opaque identifier backed by a non-zero integer.
///
/// The generated representation implements [`Id`] through its `From<NonZeroU64>`
/// conversion, while allocation policy remains with the owning module.
#[macro_export]
macro_rules! define_id {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
        $visibility struct $name(::std::num::NonZeroU64);

        impl From<::std::num::NonZeroU64> for $name {
            fn from(value: ::std::num::NonZeroU64) -> Self {
                Self(value)
            }
        }

        impl ::std::fmt::Display for $name {
            fn fmt(&self, formatter: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
                ::std::fmt::Display::fmt(&self.0, formatter)
            }
        }
    };
}

/// Defines a role-specific identifier backed by a zero-based `u32` index.
///
/// The generated type owns checked conversion from `usize` and exposes its
/// zero-based index for the storage module that owns it.
#[macro_export]
macro_rules! define_dense_id {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
        $visibility struct $name(u32);

        impl $name {
            /// Creates an identity from its zero-based storage index.
            ///
            /// # Panics
            ///
            /// Panics when the index cannot be represented by this identity.
            #[must_use]
            $visibility fn from_index(index: usize) -> Self {
                Self::try_from_index(index).expect("dense identifier space exhausted")
            }

            /// Attempts to create an identity from a zero-based storage index.
            #[must_use]
            $visibility fn try_from_index(index: usize) -> Option<Self> {
                u32::try_from(index).ok().map(Self)
            }

            /// Returns the zero-based index into the identity's owning storage.
            #[must_use]
            $visibility const fn index(self) -> usize {
                self.0 as usize
            }
        }

        impl ::std::fmt::Display for $name {
            fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
                ::std::fmt::Display::fmt(&self.0, f)
            }
        }
    };
}

/// Defines an opaque identity for values in a [`ScopedIdStore`].
///
/// The generated identity records its owning store's domain as well as its
/// dense position. It can only be constructed through the store interface.
#[macro_export]
macro_rules! define_scoped_id {
    ($(#[$meta:meta])* $visibility:vis struct $name:ident;) => {
        $(#[$meta])*
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        $visibility struct $name {
            domain: $crate::id::IdDomain,
            offset: usize,
        }

        impl $crate::id::ScopedId for $name {
            fn from_offset(domain: $crate::id::IdDomain, offset: usize) -> Self {
                Self { domain, offset }
            }

            fn offset(self, domain: $crate::id::IdDomain) -> usize {
                assert_eq!(self.domain, domain, "ID belongs to a different store");
                self.offset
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

#[derive(Debug)]
/// Monotonic allocator for one identifier type.
pub struct IdAllocator<I: Id> {
    values: NonZeroU64,
    phantom: std::marker::PhantomData<I>,
}

impl<I: Id> IdAllocator<I> {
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
    /// # Panics
    ///
    /// Panics if the identifier space is exhausted rather than returning a
    /// previously allocated identity.
    pub fn allocate(&mut self) -> I {
        let id = self.values;
        self.values = self
            .values
            .checked_add(1)
            .expect("typed identifier space exhausted");
        I::from_nonzero_u64(id)
    }
}

impl<I: Id> Default for IdAllocator<I> {
    fn default() -> Self {
        Self::new()
    }
}

/// Thread-safe monotonic allocator for a process-wide identity domain.
#[derive(Debug)]
pub struct AtomicIdAllocator<I: Id> {
    next: AtomicU64,
    phantom: std::marker::PhantomData<I>,
}

impl<I: Id> AtomicIdAllocator<I> {
    /// Creates an allocator whose first identity has the backing value one.
    #[must_use]
    pub const fn new() -> Self {
        Self::starting_at(1)
    }

    /// Creates an allocator with a caller-selected non-zero starting value.
    ///
    /// Separate starting values are useful when one semantic owner reserves a
    /// numeric partition, while the allocator continues to own advancement and
    /// exhaustion behavior.
    ///
    /// # Panics
    ///
    /// Panics if `first` is zero.
    #[must_use]
    pub const fn starting_at(first: u64) -> Self {
        assert!(first != 0, "typed identifiers must be non-zero");
        Self {
            next: AtomicU64::new(first),
            phantom: std::marker::PhantomData,
        }
    }

    /// Allocates the next identity.
    ///
    /// # Panics
    ///
    /// Panics if the identifier space is exhausted rather than returning a
    /// previously allocated identity.
    pub fn allocate(&self) -> I {
        let id = self
            .next
            .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |next| {
                next.checked_add(1)
            })
            .expect("typed identifier space exhausted");
        I::from_nonzero_u64(NonZeroU64::new(id).expect("allocator starts above zero"))
    }
}

impl<I: Id> Default for AtomicIdAllocator<I> {
    fn default() -> Self {
        Self::new()
    }
}

/// Private identity domain of one scoped dense store.
#[doc(hidden)]
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct IdDomain(NonZeroU64);

impl From<NonZeroU64> for IdDomain {
    fn from(value: NonZeroU64) -> Self {
        Self(value)
    }
}

impl IdDomain {
    fn fresh() -> Self {
        static DOMAINS: AtomicIdAllocator<IdDomain> = AtomicIdAllocator::new();
        DOMAINS.allocate()
    }
}

/// Internal contract implemented by IDs created with [`crate::define_scoped_id`].
#[doc(hidden)]
pub trait ScopedId: Copy {
    /// Creates an identity in `domain` for one dense storage offset.
    fn from_offset(domain: IdDomain, offset: usize) -> Self;

    /// Returns the offset after verifying that this identity belongs to `domain`.
    fn offset(self, domain: IdDomain) -> usize;
}

/// Append-only dense storage indexed by a role-specific, store-qualified identity.
///
/// Cloning a store preserves its identity domain so transactional snapshots can
/// continue to use identities allocated before the snapshot.
#[derive(Clone, Debug)]
pub struct ScopedIdStore<I, T> {
    domain: IdDomain,
    values: Vec<T>,
    id: std::marker::PhantomData<I>,
}

impl<I: ScopedId, T> ScopedIdStore<I, T> {
    /// Creates an empty store with a fresh identity domain.
    #[must_use]
    pub fn new() -> Self {
        Self {
            domain: IdDomain::fresh(),
            values: Vec::new(),
            id: std::marker::PhantomData,
        }
    }

    /// Returns the identity that the next insertion will receive.
    ///
    /// The identity is not valid for lookup until a value is inserted.
    #[must_use]
    pub fn next_id(&self) -> I {
        I::from_offset(self.domain, self.values.len())
    }

    /// Appends `value` and returns its identity.
    pub fn push(&mut self, value: T) -> I {
        let id = self.next_id();
        self.values.push(value);
        id
    }

    /// Iterates over identities and stored values in insertion order.
    pub fn iter(&self) -> impl Iterator<Item = (I, &T)> {
        self.values
            .iter()
            .enumerate()
            .map(|(offset, value)| (I::from_offset(self.domain, offset), value))
    }

    /// Returns stored values in insertion order.
    #[must_use]
    pub fn as_slice(&self) -> &[T] {
        &self.values
    }

    /// Verifies that `id` belongs to this store.
    ///
    /// This also verifies that the identity currently names an inserted value.
    pub fn validate(&self, id: I) {
        let _ = &self[id];
    }
}

impl<I: ScopedId, T> Default for ScopedIdStore<I, T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<I: ScopedId, T> Index<I> for ScopedIdStore<I, T> {
    type Output = T;

    fn index(&self, id: I) -> &Self::Output {
        &self.values[id.offset(self.domain)]
    }
}

impl<I: ScopedId, T> IndexMut<I> for ScopedIdStore<I, T> {
    fn index_mut(&mut self, id: I) -> &mut Self::Output {
        &mut self.values[id.offset(self.domain)]
    }
}

/// Stable association between semantic keys and allocated typed identifiers.
///
/// Repeatedly interning an equal key returns the same identifier. New keys
/// receive identifiers from this registry's private allocation domain.
#[derive(Debug)]
pub struct IdRegistry<K, I: Id> {
    entries: std::collections::HashMap<K, I>,
    ids: IdAllocator<I>,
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
            ids: IdAllocator::new(),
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
    use super::{AtomicIdAllocator, IdRegistry, ScopedIdStore};

    crate::define_dense_id! {
        struct DenseTestId;
    }

    crate::define_scoped_id! {
        struct ScopedTestId;
    }

    crate::define_id! {
        struct TestId;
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
    fn atomic_allocator_advances_one_identity_domain() {
        let allocator = AtomicIdAllocator::<TestId>::new();

        assert_ne!(allocator.allocate(), allocator.allocate());
    }

    #[test]
    fn dense_id_checks_and_recovers_storage_indices() {
        let id = DenseTestId::from_index(12);

        assert_eq!(id.index(), 12);
        assert!(DenseTestId::try_from_index(u32::MAX as usize + 1).is_none());
    }

    #[test]
    #[should_panic(expected = "ID belongs to a different store")]
    fn scoped_ids_reject_a_different_store() {
        let mut first = ScopedIdStore::<ScopedTestId, _>::new();
        let second = ScopedIdStore::<ScopedTestId, i32>::new();
        let id = first.push(1);

        let _ = second[id];
    }
}
