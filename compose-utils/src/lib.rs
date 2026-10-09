//! Small identity, lifetime, and tracing utilities shared across Compose crates.
//!
//! Use [`id`] for strongly typed dense or monotonically allocated identities,
//! [`Static`] when equality must follow a static value's address, and [`defer`]
//! to run a mutation when a temporary mutable handle leaves scope.
//! Garbage-collected runtime types use the re-exported tracing traits and derive
//! support.
//!
//! # Example
//!
//! ```
//! let mut value = 0;
//! {
//!     let mut value = compose_utils::defer(&mut value, |value| *value += 1);
//!     *value = 4;
//! }
//! assert_eq!(value, 5);
//! ```

/// Monotonic typed-ID allocation.
pub mod id;
mod trace;

use std::hash::Hash;
use std::ops::{Deref, DerefMut};

pub use trace::*;

/// Copyable wrapper whose equality and hash use the address of a static value.
///
/// Two equal values at distinct addresses remain distinct. This is appropriate
/// for interned singleton descriptors, not ordinary value equality.
#[derive(Debug)]
pub struct Static<T: 'static>(pub &'static T);

impl<T> Deref for Static<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        self.0
    }
}

impl<T> Copy for Static<T> {}

impl<T> Clone for Static<T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Eq for Static<T> {}

impl<T> PartialEq for Static<T> {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self.0, other.0)
    }
}

impl<T> Hash for Static<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        state.write_usize(std::ptr::from_ref(self.0) as _);
    }
}

/// Returns mutable access to `thing` and calls `deferred` when the handle drops.
///
/// The callback runs during normal return and unwinding. Leaking the handle (for
/// example with `mem::forget`) also leaks the deferred effect.
pub fn defer<T, F: FnOnce(&mut T)>(thing: &mut T, deferred: F) -> impl DerefMut<Target = T> {
    struct DeferHandle<'a, T, F: FnOnce(&mut T)> {
        thing: &'a mut T,
        deferred: Option<F>,
    }

    impl<'a, T, F: FnOnce(&mut T)> Drop for DeferHandle<'a, T, F> {
        fn drop(&mut self) {
            std::mem::take(&mut self.deferred).expect("deferred function")(self.thing);
        }
    }

    impl<T, F: FnOnce(&mut T)> Deref for DeferHandle<'_, T, F> {
        type Target = T;

        fn deref(&self) -> &Self::Target {
            self.thing
        }
    }

    impl<T, F: FnOnce(&mut T)> DerefMut for DeferHandle<'_, T, F> {
        fn deref_mut(&mut self) -> &mut Self::Target {
            self.thing
        }
    }

    DeferHandle {
        thing,
        deferred: Some(deferred),
    }
}
