//! Snapshot iteration over heap-managed vectors.

use compose_library::diag::SourceResult;
use compose_library::foundations::iterator::ValueIterator;
use compose_library::foundations::types::Vector;
use compose_library::gc::{Trace, UntypedRef};
use compose_library::{Value, Vm};
use ecow::EcoVec;
use std::sync::{Arc, Mutex};

/// A snapshot iterator whose clones share their current position.
#[derive(Debug, Clone)]
pub struct VecIter {
    /// Element snapshot, independent of subsequent vector mutations.
    arr: EcoVec<Value>,
    /// Shared position of the next element to yield.
    index: Arc<Mutex<usize>>,
}

impl PartialEq for VecIter {
    fn eq(&self, other: &Self) -> bool {
        if self.arr != other.arr {
            return false;
        }

        super::shared_state_eq(&self.index, &other.index)
    }
}

impl VecIter {
    /// Snapshot a vector and begin iteration at its first element.
    pub fn new(arr: &Vector) -> Self {
        Self {
            arr: EcoVec::from(arr.values.as_slice()),
            index: Arc::new(Mutex::new(0)),
        }
    }
}

impl From<EcoVec<Value>> for VecIter {
    fn from(arr: EcoVec<Value>) -> Self {
        Self {
            arr,
            index: Arc::new(Mutex::new(0)),
        }
    }
}

impl ValueIterator for VecIter {
    fn next(&self, vm: &mut dyn Vm) -> SourceResult<Option<Value>> {
        self.nth(vm, 0)
    }

    fn nth(&self, _: &mut dyn Vm, n: usize) -> SourceResult<Option<Value>> {
        let mut idx = self
            .index
            .lock()
            .expect("vector iterator state lock poisoned");

        let Some(new_idx) = idx.checked_add(n) else {
            return Ok(None);
        };

        if new_idx >= self.arr.len() {
            return Ok(None);
        }

        let item = &self.arr[new_idx];

        *idx = new_idx + 1; // +1 to set index at next item

        Ok(Some(item.clone()))
    }
}

impl Trace for VecIter {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for item in &self.arr {
            item.visit_refs(f);
        }
    }
}
