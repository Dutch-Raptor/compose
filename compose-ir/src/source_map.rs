//! Source provenance attached to IR without participating in semantics.

use crate::SourceId;
use ecow::{EcoString, EcoVec};
use serde::{Deserialize, Serialize};
use std::ops::Range;

/// Authored location from which an IR item originated.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct SourceOrigin {
    /// Display path of the source snapshot.
    pub file: EcoString,
    /// UTF-8 byte range when the item came from contiguous authored text.
    pub range: Option<Range<usize>>,
}

/// Program-local provenance table.
///
/// Source identities may be absent from generated IR. Consumers must never use
/// them for type equality, dispatch, ownership, or control-flow decisions.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct SourceMap {
    origins: EcoVec<SourceOrigin>,
}

impl SourceMap {
    /// Records a source origin and returns its dense identity.
    ///
    /// Equal origins are intentionally not interned: distinct IR items may need
    /// independent provenance entries even when they share an authored span.
    ///
    /// # Panics
    ///
    /// Panics only if one IR contains more than `u32::MAX` provenance entries.
    pub fn push(&mut self, origin: SourceOrigin) -> SourceId {
        let id = SourceId::from_index(self.origins.len())
            .expect("one IR cannot contain more than u32::MAX source origins");
        self.origins.push(origin);
        id
    }

    /// Returns provenance, or `None` for an absent/foreign identity.
    #[must_use]
    pub fn get(&self, id: SourceId) -> Option<&SourceOrigin> {
        self.origins.get(id.index())
    }

    /// Returns the number of provenance entries.
    #[must_use]
    pub const fn len(&self) -> usize {
        self.origins.len()
    }

    /// Returns whether no source provenance has been recorded.
    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.origins.is_empty()
    }

    /// Iterates over provenance entries in stable identity order.
    pub fn iter(&self) -> impl ExactSizeIterator<Item = (SourceId, &SourceOrigin)> {
        self.origins.iter().enumerate().map(|(index, origin)| {
            (
                SourceId::from_index(index).expect("table indices are representable"),
                origin,
            )
        })
    }
}
