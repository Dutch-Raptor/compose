//! Mark-and-sweep traversal over traced heap roots.

use compose_library::gc::trigger::GcEvent;
use compose_library::gc::{Heap, Trace};
use slotmap::SecondaryMap;
use std::collections::VecDeque;
use std::time::{Duration, Instant};

impl Heap {
    pub fn maybe_gc(&mut self, root: &impl Trace) -> Option<CollectionStats> {
        if !self.policy.on_event(&GcEvent::MaybeGc, &self.metadata()) {
            return None;
        }
        Some(self.clean(root))
    }

    pub fn clean(&mut self, root: &impl Trace) -> CollectionStats {
        let start = Instant::now();
        let mut worklist = VecDeque::new();

        root.visit_refs(&mut |key| worklist.push_back(key));

        let mut marked = SecondaryMap::new();
        while let Some(key) = worklist.pop_front() {
            if marked.insert(key, ()).is_some() {
                continue;
            }

            let Some(item) = self.map.get(key) else {
                continue;
            };

            item.visit_refs(&mut |key| worklist.push_back(key));
        }

        let mut swept = 0;
        let total_allocated = self.map.len();

        self.map.retain(|key, _| {
            let keep = marked.contains_key(key);
            if !keep {
                swept += 1;
            }
            keep
        });

        let gc_duration = start.elapsed();

        let result = CollectionStats {
            swept,
            total_allocated,
            gc_duration,
        };

        self.policy.after_gc(&result, &self.metadata());

        result
    }
}

#[derive(Debug)]
pub struct CollectionStats {
    /// Number of items removed.
    pub swept: usize,
    /// Number of allocated items before collection.
    pub total_allocated: usize,
    /// Time spent tracing and sweeping.
    pub gc_duration: Duration,
}

impl CollectionStats {
    /// Number of items retained after collection.
    #[must_use]
    pub fn marked(&self) -> usize {
        self.total_allocated - self.swept
    }
}
