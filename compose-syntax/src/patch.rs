//! Ordered, non-overlapping source replacements and patch application.

use crate::span::HasSpan;
use ecow::{EcoString, EcoVec};
use std::ops::Range;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
/// Byte-oriented edit against one source snapshot.
pub enum Patch {
    /// Inserts text at a UTF-8 byte boundary.
    Insert {
        /// Byte index within the source.
        at: usize,
        /// Text inserted before the byte at `at`.
        text: EcoString,
    },
    /// Replaces a half-open byte range.
    Replace {
        /// Byte range removed from the source.
        range: Range<usize>,
        /// Text inserted in place of `range`.
        text: EcoString,
    },
    /// Deletes a half-open byte range.
    Delete {
        /// Byte range removed from the source.
        range: Range<usize>,
    },
}

impl Patch {
    /// Applies this patch directly to `source`.
    ///
    /// # Panics
    ///
    /// Panics when positions are out of bounds or not UTF-8 boundaries.
    pub fn apply(&self, source: &mut String) {
        match self {
            Patch::Insert { at, text } => source.insert_str(*at, text),
            Patch::Replace { range, text } => source.replace_range(range.clone(), text),
            Patch::Delete { range } => source.replace_range(range.clone(), ""),
        }
    }

    /// Returns a new patch shifted by `delta` bytes (positive or negative).
    /// An out-of-bounds shift is rejected.
    pub fn shifted(self, delta: isize) -> Result<Patch, PatchError> {
        fn shift_pos(pos: usize, delta: isize) -> Result<usize, PatchError> {
            pos.checked_add_signed(delta).ok_or(PatchError::OutOfBounds)
        }

        Ok(match self {
            Patch::Insert { at, text } => Patch::Insert {
                at: shift_pos(at, delta)?,
                text,
            },
            Patch::Replace { range, text } => Patch::Replace {
                range: shift_pos(range.start, delta)?..shift_pos(range.end, delta)?,
                text,
            },
            Patch::Delete { range } => Patch::Delete {
                range: shift_pos(range.start, delta)?..shift_pos(range.end, delta)?,
            },
        })
    }

    fn range(&self) -> Range<usize> {
        match self {
            Patch::Insert { at, .. } => *at..*at,
            Patch::Replace { range, .. } => range.clone(),
            Patch::Delete { range } => range.clone(),
        }
    }

    fn start_pos(&self) -> usize {
        match self {
            Patch::Insert { at, .. } => *at,
            Patch::Replace { range, .. } => range.start,
            Patch::Delete { range } => range.start,
        }
    }

    fn conflicts_with(&self, other: &Patch) -> bool {
        let r1 = self.range();
        let r2 = other.range();

        if r1.end > r2.start && r2.end > r1.start {
            return true;
        }

        if let Patch::Insert { at, .. } = self
            && *at > r2.start
            && *at < r2.end
        {
            return true;
        }
        if let Patch::Insert { at, .. } = other
            && *at > r1.start
            && *at < r1.end
        {
            return true;
        }

        false
    }
}

/// Ordered collection of patches with conflict validation and safe application.
pub struct PatchEngine {
    patches: Vec<Patch>,
}

#[derive(Debug, Clone)]
/// Reason a patch collection cannot be constructed or applied.
pub enum PatchError {
    /// A node edit targeted a detached span.
    SpanWithoutRange,
    /// Shifting an edit would produce a negative byte position.
    OutOfBounds,
    /// Two edits overlap incompatibly.
    Conflict {
        /// First conflicting edit.
        a: Arc<Patch>,
        /// Second conflicting edit.
        b: Arc<Patch>,
    },
}

impl PatchEngine {
    /// Creates an empty patch collection.
    pub fn new() -> Self {
        Self { patches: vec![] }
    }

    /// Appends one patch; conflicts are checked during application.
    pub fn add_patch(&mut self, patch: Patch) {
        self.patches.push(patch);
    }

    /// Appends multiple patches; conflicts are checked during application.
    pub fn add_patches(&mut self, patches: impl IntoIterator<Item = Patch>) {
        self.patches.extend(patches);
    }

    /// Queues an insertion at a node's start.
    pub fn insert_before(
        &mut self,
        node: &impl HasSpan,
        text: impl Into<EcoString>,
    ) -> Result<(), PatchError> {
        let span = node.span();
        self.add_patch(Patch::Insert {
            at: span.range().ok_or(PatchError::SpanWithoutRange)?.start,
            text: text.into(),
        });

        Ok(())
    }

    /// Queues an insertion at a node's end.
    pub fn insert_after(
        &mut self,
        node: &impl HasSpan,
        text: impl Into<EcoString>,
    ) -> Result<(), PatchError> {
        let span = node.span();
        self.add_patch(Patch::Insert {
            at: span.range().ok_or(PatchError::SpanWithoutRange)?.end,
            text: text.into(),
        });

        Ok(())
    }

    /// Queues replacement of a node's full span.
    pub fn replace_node(
        &mut self,
        node: &impl HasSpan,
        text: impl Into<EcoString>,
    ) -> Result<(), PatchError> {
        let span = node.span();
        self.add_patch(Patch::Replace {
            range: span.range().ok_or(PatchError::SpanWithoutRange)?,
            text: text.into(),
        });

        Ok(())
    }

    /// Queues deletion of a node's full span.
    pub fn delete_node(&mut self, node: &impl HasSpan) -> Result<(), PatchError> {
        self.add_patch(Patch::Delete {
            range: node.span().range().ok_or(PatchError::SpanWithoutRange)?,
        });

        Ok(())
    }

    fn check_conflicts(&self) -> Result<(), PatchError> {
        for (i, p1) in self.patches.iter().enumerate() {
            for p2 in self.patches.iter().skip(i + 1) {
                if p1.conflicts_with(p2) {
                    return Err(PatchError::Conflict {
                        a: Arc::new(p1.clone()),
                        b: Arc::new(p2.clone()),
                    });
                }
            }
        }
        Ok(())
    }

    /// Applies every non-conflicting patch to a complete source string.
    pub fn apply_all(self, source: &str) -> Result<String, PatchError> {
        self.apply_all_with_offset(source, 0)
    }

    /// Applies patches wholly contained in a source snippet.
    ///
    /// Patch coordinates are absolute to the original source; `base_offset`
    /// identifies the snippet's starting byte. Patches outside it are ignored.
    pub fn apply_all_with_offset(
        mut self,
        snippet: &str,
        base_offset: usize,
    ) -> Result<String, PatchError> {
        self.check_conflicts()?;

        let mut result = snippet.to_string();
        self.patches.sort_by_key(|p| p.start_pos());
        self.patches.reverse();

        let offset = -(base_offset as isize);
        for patch in self.patches.iter().filter(|p| {
            p.range().start >= base_offset && p.range().end <= base_offset + snippet.len()
        }) {
            patch.clone().shifted(offset)?.apply(&mut result);
        }

        Ok(result)
    }

    pub(crate) fn get_patches(&self) -> EcoVec<Patch> {
        self.patches.iter().cloned().collect()
    }
}

impl Default for PatchEngine {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shifting_a_delete_moves_both_bounds() {
        assert_eq!(
            Patch::Delete { range: 8..12 }.shifted(-3).unwrap(),
            Patch::Delete { range: 5..9 }
        );
    }

    #[test]
    fn shifting_rejects_positions_before_the_source_start() {
        assert!(matches!(
            Patch::Delete { range: 2..4 }.shifted(-3),
            Err(PatchError::OutOfBounds)
        ));
    }
}
