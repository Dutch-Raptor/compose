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

        // Load the positions of each iterator.
        let pos_a = self.index.lock().expect("Poisoned");
        let pos_b = self.index.lock().expect("Poisoned");

        if *pos_a != *pos_b {
            return false;
        }

        true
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
        let mut idx = self.index.lock().expect("Poisoned");

        let new_idx = *idx + n;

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
