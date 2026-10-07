//! Explicit shared boxes for state that must outlive one binding.
//!
//! [`Boxed`] owns a traced heap handle. Use [`Boxed::new`] to allocate a value,
//! then access it through the active VM heap; cloning the box preserves shared
//! identity.

use crate::gc::HeapRef;
use compose_library::Value;
use compose_library::gc::{Heap, UntypedRef};
use compose_library::vm::Vm;
use compose_macros::func;
use compose_macros::{scope, ty};
use std::fmt::{Debug, Display, Formatter};

#[ty(scope, cast, name = "box")]
#[derive(Clone, Debug, PartialEq)]
pub struct Boxed(HeapRef<Value>);

impl Boxed {
    pub fn get<'a>(&self, heap: &'a Heap) -> Option<&'a Value> {
        heap.get(self.0)
    }

    pub fn get_mut<'a>(&self, heap: &'a mut Heap) -> Option<&'a mut Value> {
        heap.get_mut(self.0)
    }

    pub fn key(&self) -> UntypedRef {
        self.0.key()
    }
}

#[scope]
impl Boxed {
    #[func(runtime_only)]
    pub fn new(vm: &mut dyn Vm, value: Value) -> Self {
        Self(vm.heap_mut().alloc(value))
    }

    #[func(runtime_only)]
    pub fn shallow_clone(&self, vm: &mut dyn Vm) -> Self {
        let inner = self.0.get_unwrap(vm.heap()).clone();

        Self(vm.heap_mut().alloc(inner))
    }
}

impl Display for Boxed {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "box({:?})", self.0)
    }
}
