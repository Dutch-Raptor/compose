//! Heap-managed ordered vectors.
//!
//! [`VecValue`] is the shared Compose-facing handle and [`Vector`] is its traced
//! storage. The static checker enforces homogeneous element types; runtime
//! storage therefore contains ordinary [`Value`] entries.

use crate::repr::Repr;
use compose_library::diag::{At, SourceResult, StrResult};
use compose_library::foundations::iterator::{Iter, IterValue, VecIter};
use compose_library::foundations::ops::Comparison;
use compose_library::gc::{Heap, HeapRef, Trace, UntypedRef};
use compose_library::{Value, Vm};
use compose_macros::{func, scope, ty};
use compose_syntax::Span;
use ecow::{EcoString, eco_format};
use std::ops::{Deref, DerefMut};

/// A shared garbage-collected handle to a Compose Vec.
#[ty(scope, cast, name = "Vec", parameters = 1)]
#[derive(Debug, Clone, PartialEq)]
pub struct VecValue(HeapRef<Vector>);

/// Heap-allocated runtime storage; the checker owns the homogeneous element contract.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Vector {
    /// Elements in insertion order, traced by the owning heap.
    pub(crate) values: Vec<Value>,
}

impl From<Vec<Value>> for Vector {
    fn from(value: Vec<Value>) -> Self {
        Self { values: value }
    }
}

impl Deref for Vector {
    type Target = Vec<Value>;

    fn deref(&self) -> &Self::Target {
        &self.values
    }
}

impl DerefMut for Vector {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.values
    }
}

impl Trace for Vector {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for v in &self.values {
            v.visit_refs(f);
        }
    }
}

impl Vector {
    fn contains_value(&self, value: &Value, heap: &Heap) -> StrResult<bool> {
        for item in &self.values {
            if item.equals(value, heap)? {
                return Ok(true);
            }
        }
        Ok(false)
    }
}

impl VecValue {
    /// Allocate an empty vector in the supplied heap.
    pub fn new(heap: &mut Heap) -> Self {
        Self(heap.alloc(Vector::default()))
    }

    /// Allocate a vector from already evaluated values in source order.
    pub fn from_values(heap: &mut Heap, values: Vec<Value>) -> Self {
        Self(heap.alloc(Vector::from(values)))
    }

    /// Read an integer index; out-of-range access returns `None`.
    pub fn index(
        &self,
        index: Value,
        index_span: Span,
        heap: &Heap,
    ) -> SourceResult<Option<Value>> {
        let index_as_int = index.cast::<usize>().at(index_span)?;

        let vector = self.0.get_unwrap(heap);
        Ok(vector.get(index_as_int).cloned())
    }

    /// Expose the storage handle for heap-aware runtime operations.
    pub fn heap_ref(&self) -> HeapRef<Vector> {
        self.0
    }
}

impl Trace for VecValue {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        f(self.0.key());
    }
}

impl Repr for VecValue {
    fn repr(&self, vm: &dyn Vm) -> EcoString {
        let self_ = self.0.try_get(vm.heap()).expect("vector value");

        let items = self_.values.iter().map(|v| v.repr(vm)).collect::<Vec<_>>();

        eco_format!("[{}]", items.join(", "))
    }
}

impl VecValue {
    /// Borrow storage, reporting an invalid heap handle as a runtime error.
    pub(crate) fn try_get<'a>(&self, heap: &'a Heap) -> StrResult<&'a Vector> {
        self.0.try_get(heap)
    }
}

#[scope]
impl VecValue {
    /// Construct the empty Vec exposed as `Vec::new`.
    #[func(name = "new", signature = "<Item>() -> Vec<Item>")]
    pub fn construct(vm: &mut dyn Vm) -> Self {
        Self::new(vm.heap_mut())
    }

    /// Return the number of stored elements.
    #[func(signature = "<Item>(Vec<Item>) -> Int")]
    fn len(&self, vm: &dyn Vm) -> StrResult<usize> {
        Ok(self.0.try_get(vm.heap())?.len())
    }

    /// Whether the vector has no elements.
    #[func(signature = "<Item>(Vec<Item>) -> Bool")]
    fn is_empty(&self, vm: &dyn Vm) -> StrResult<bool> {
        Ok(self.0.try_get(vm.heap())?.is_empty())
    }

    /// Append an element; static checking enforces its declared element type.
    #[func(signature = "<Item>(Vec<Item>, Item) -> ()")]
    fn push(&mut self, vm: &mut dyn Vm, value: Value) -> StrResult<()> {
        let vector = self.0.try_get_mut(vm.heap_mut())?;

        vector.push(value);

        Ok(())
    }

    /// Remove the last element, or return `None` when empty.
    #[func(runtime_only)]
    fn pop(&mut self, vm: &mut dyn Vm) -> StrResult<Option<Value>> {
        let vector = self.0.try_get_mut(vm.heap_mut())?;

        Ok(vector.pop())
    }

    /// Allocate new storage while preserving shared handles inside elements.
    #[func(runtime_only)]
    pub fn shallow_clone(&self, vm: &mut dyn Vm) -> Self {
        let clone = self.0.get_unwrap(vm.heap()).clone();

        Self(vm.heap_mut().alloc(clone))
    }

    /// Iterate over a snapshot of the current elements.
    #[func(runtime_only)]
    pub fn iter(&self, vm: &mut dyn Vm) -> StrResult<IterValue> {
        let vector = self.0.try_get(vm.heap())?;

        let iter = Iter::Vector(VecIter::new(vector));
        Ok(IterValue::new(iter, vm))
    }

    /// Compare stored elements using runtime value equality.
    #[func(runtime_only)]
    pub fn contains(&self, vm: &mut dyn Vm, value: Value) -> StrResult<bool> {
        let vector = self.0.try_get(vm.heap())?;
        vector.contains_value(&value, vm.heap())
    }

    /// Clone the element at an index, or return `None` when out of range.
    #[func(runtime_only)]
    pub fn get(&self, vm: &mut dyn Vm, index: usize) -> StrResult<Option<Value>> {
        let vector = self.0.try_get(vm.heap())?;
        Ok(vector.get(index).cloned())
    }
}

#[cfg(test)]
mod tests {
    use super::{VecValue, Vector};
    use crate::Value;
    use crate::gc::Heap;

    #[test]
    fn containment_uses_value_semantics_for_nested_collections() {
        let mut heap = Heap::new();
        let stored = VecValue::from_values(&mut heap, vec![Value::Int(1)]);
        let sought = VecValue::from_values(&mut heap, vec![Value::Int(1)]);
        let vector = Vector::from(vec![Value::Vec(stored)]);

        assert!(
            vector
                .contains_value(&Value::Vec(sought), &heap)
                .expect("comparable vectors")
        );
    }
}
