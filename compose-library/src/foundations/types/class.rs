//! Runtime storage for user-defined class instances.
//!
//! [`ClassValue`] retains nominal type metadata and a heap-managed field map.
//! Cloning a class value preserves the instance's field identity.

use crate::Value;
use crate::foundations::types::{Map, Type};
use crate::gc::{Heap, HeapRef, Trace, UntypedRef};
use ecow::EcoString;
use std::collections::HashMap;

#[derive(Debug, Clone, PartialEq)]
pub struct ClassValue {
    ty: Type,
    fields: HeapRef<Map>,
}

impl ClassValue {
    pub fn new(heap: &mut Heap, ty: Type, fields: HashMap<EcoString, Value>) -> Self {
        Self {
            ty,
            fields: heap.alloc(fields.into()),
        }
    }

    pub fn ty(&self) -> Type {
        self.ty.clone()
    }

    pub fn field<'a>(&self, heap: &'a Heap, name: &str) -> Option<&'a Value> {
        self.fields.get_unwrap(heap).get(name)
    }

    pub fn field_mut<'a>(&self, heap: &'a mut Heap, name: &str) -> Option<&'a mut Value> {
        self.fields.get_mut_unwrap(heap).get_mut(name)
    }
}

impl Trace for ClassValue {
    fn visit_refs(&self, visit: &mut dyn FnMut(UntypedRef)) {
        visit(self.fields.key());
        self.ty.visit_refs(visit);
    }
}
