//! Policies that decide when heap activity requests a collection.

use compose_library::gc::CollectionStats;
use std::fmt::Debug;

pub trait GcTriggerPolicy: Debug {
    /// Should this event trigger a clean?
    fn on_event(&mut self, event: &GcEvent, metadata: &HeapMetadata) -> bool;

    fn after_gc(&mut self, _stats: &CollectionStats, _metadata: &HeapMetadata) {}
}
pub enum GcEvent {
    MaybeGc,
}

#[derive(Debug)]
pub struct HeapMetadata {
    pub heap_size: usize,
}

#[derive(Debug)]
pub struct SimplePolicy {
    pub(crate) heap_size_threshold: usize,
}

impl GcTriggerPolicy for SimplePolicy {
    fn on_event(&mut self, _: &GcEvent, metadata: &HeapMetadata) -> bool {
        metadata.heap_size > self.heap_size_threshold
    }
}
