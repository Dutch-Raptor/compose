//! Allocation of non-zero, monotonically increasing typed identifiers.
//!
//! Implement [`crate::id::Id`] for a role-specific wrapper, then use
//! [`crate::id::IdStore`] to allocate
//! values within one identity domain. Keep clones out of the same domain because
//! each clone continues from the same sequence position.

use std::num::NonZeroU64;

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
    pub fn new() -> Self {
        Self {
            values: NonZeroU64::new(1).expect("IdStore must be non-zero"),
            phantom: std::marker::PhantomData,
        }
    }

    /// Returns the current identifier and advances the store.
    ///
    /// At `u64::MAX` the saturating counter can no longer advance, so subsequent
    /// calls return the same identifier.
    pub fn next(&mut self) -> I {
        let id = self.values;
        self.values = self.values.saturating_add(1);
        I::from_nonzero_u64(id)
    }

    /// Returns the identifier that [`Self::next`] would currently allocate,
    /// without advancing the store.
    pub fn current(&self) -> I {
        I::from_nonzero_u64(self.values)
    }
}

impl<I: Id> Default for IdStore<I> {
    fn default() -> Self {
        Self::new()
    }
}
