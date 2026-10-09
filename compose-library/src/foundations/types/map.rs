//! Heap-managed string-keyed maps.
//!
//! [`MapValue`] is the Compose-facing shared handle and [`Map`] is its traced
//! storage. Construct maps with the active heap so contained values remain
//! reachable during garbage collection.

use crate::repr::Repr;
use compose_library::diag::StrResult;
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::iterator::{IterValue, VecIter};
use compose_library::foundations::ops::Comparison;
use compose_library::gc::{Heap, HeapRef, Trace, UntypedRef};
use compose_library::{Value, Vm};
use compose_macros::func;
use compose_macros::{scope, ty};
use ecow::{EcoString, EcoVec};
use std::collections::HashMap;
use std::ops::{Deref, DerefMut};

#[ty(scope, cast, name = "Map")]
#[derive(Debug, Clone, PartialEq)]
pub struct MapValue(HeapRef<Map>);

impl Trace for MapValue {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        f(self.0.key())
    }
}

impl MapValue {
    pub fn new(heap: &mut Heap) -> Self {
        Self(heap.alloc(Map::default()))
    }

    pub fn from_values(heap: &mut Heap, values: HashMap<EcoString, Value>) -> Self {
        Self(heap.alloc(values.into()))
    }

    pub fn shallow_clone(&self, vm: &mut dyn Vm) -> Self {
        let clone = self.0.get_unwrap(vm.heap()).clone();

        Self(vm.heap_mut().alloc(clone))
    }

    pub fn heap_ref(&self) -> HeapRef<Map> {
        self.0
    }
}

#[scope]
impl MapValue {
    #[func(runtime_only)]
    pub fn get(&self, vm: &dyn Vm, key: EcoString) -> Option<Value> {
        self.0.get_unwrap(vm.heap()).get(&key).cloned()
    }

    #[func(runtime_only)]
    pub fn insert(&mut self, vm: &mut dyn Vm, key: EcoString, value: Value) {
        self.0.get_mut_unwrap(vm.heap_mut()).insert(key, value);
    }

    #[func(runtime_only)]
    pub fn len(&self, vm: &dyn Vm) -> usize {
        self.0.get_unwrap(vm.heap()).len()
    }

    #[func(runtime_only)]
    pub fn contains_key(&self, vm: &dyn Vm, key: EcoString) -> bool {
        self.0.get_unwrap(vm.heap()).contains_key(&key)
    }

    #[func(runtime_only)]
    pub fn values(&self, vm: &mut dyn Vm) -> IterValue {
        let values: EcoVec<_> = self.0.get_unwrap(vm.heap()).values().cloned().collect();

        IterValue::new(VecIter::from(values).into(), vm)
    }

    #[func(runtime_only)]
    pub fn keys(&self, vm: &mut dyn Vm) -> IterValue {
        let keys: EcoVec<_> = self
            .0
            .get_unwrap(vm.heap())
            .keys()
            .map(|s| s.as_str().into_value())
            .collect();

        IterValue::new(VecIter::from(keys).into(), vm)
    }
}

impl Repr for MapValue {
    fn repr(&self, vm: &dyn Vm) -> EcoString {
        let inner = self.0.get_unwrap(vm.heap());
        let mut entries: Vec<_> = inner.iter().collect();
        entries.sort_unstable_by_key(|(key, _)| key.as_str());
        let mut repr = EcoString::new();
        repr.push_str("{\n");
        for (key, value) in entries {
            repr.push_str(&format!("\t{}: {},\n", key, value.repr(vm)));
        }
        repr.push('}');
        repr
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct Map {
    values: HashMap<EcoString, Value>,
}

impl Comparison for Map {
    fn equals(&self, other: &Self, heap: &Heap) -> StrResult<bool> {
        if self.values.len() != other.values.len() {
            return Ok(false);
        }
        for (key, left) in &self.values {
            let Some(right) = other.values.get(key) else {
                return Ok(false);
            };
            if !left.equals(right, heap)? {
                return Ok(false);
            }
        }
        Ok(true)
    }
}

impl Trace for Map {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for (_, value) in self.values.iter() {
            value.visit_refs(f);
        }
    }
}

impl Deref for Map {
    type Target = HashMap<EcoString, Value>;

    fn deref(&self) -> &Self::Target {
        &self.values
    }
}

impl DerefMut for Map {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.values
    }
}

impl From<HashMap<EcoString, Value>> for Map {
    fn from(values: HashMap<EcoString, Value>) -> Self {
        Self { values }
    }
}

#[cfg(test)]
mod tests {
    use super::Map;
    use crate::Value;
    use crate::foundations::ops::Comparison;
    use crate::foundations::types::VecValue;
    use crate::gc::Heap;
    use ecow::EcoString;
    use std::collections::HashMap;

    #[test]
    fn map_equality_uses_value_semantics_for_nested_collections() {
        let mut heap = Heap::new();
        let left_vector = VecValue::from_values(&mut heap, vec![Value::Int(1)]);
        let right_vector = VecValue::from_values(&mut heap, vec![Value::Int(1)]);
        let left = Map::from(HashMap::from([(
            EcoString::from("items"),
            Value::Vec(left_vector),
        )]));
        let right = Map::from(HashMap::from([(
            EcoString::from("items"),
            Value::Vec(right_vector),
        )]));

        assert!(left.equals(&right, &heap).expect("comparable maps"));
    }
}
