//! Revisioned disk sources with optional in-memory editor overlays.

use compose_syntax::{FileId, Source};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

/// Monotonic version of source state observed by a [`SourceStore`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SourceRevision(u64);

#[derive(Clone, Copy, Debug, Default)]
struct RevisionClock(SourceRevision);

impl RevisionClock {
    const fn current(self) -> SourceRevision {
        self.0
    }

    const fn advance(&mut self) -> SourceRevision {
        self.0.0 = self.0.0.checked_add(1).expect("source revision exhausted");
        self.0
    }
}

/// A parsed source at a monotonically increasing service revision.
#[derive(Clone, Debug)]
pub struct SourceSnapshot {
    pub source: Source,
    pub revision: SourceRevision,
}

/// Disk snapshots with editor overlays. Callers explicitly refresh changed disk
/// files; completion queries can reuse snapshots without filesystem reads.
#[derive(Clone, Debug, Default)]
pub struct SourceStore {
    disk: HashMap<PathBuf, SourceSnapshot>,
    overlays: HashMap<PathBuf, SourceSnapshot>,
    revision: RevisionClock,
}

impl SourceStore {
    /// Returns the latest source revision observed by this store.
    #[must_use]
    pub const fn revision(&self) -> SourceRevision {
        self.revision.current()
    }

    fn snapshot(&mut self, path: &Path, text: String) -> SourceSnapshot {
        SourceSnapshot {
            source: Source::new(FileId::new(path), text),
            revision: self.revision.advance(),
        }
    }

    /// Returns whether a disk source or editor overlay exists at `path`.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn contains(&self, path: &Path) -> std::io::Result<bool> {
        let key = crate::identity(path)?;
        Ok(self.overlays.contains_key(&key) || path.is_file())
    }

    /// Open-buffer text wins even when no file has been saved yet.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn set_overlay(&mut self, path: &Path, text: String) -> std::io::Result<SourceRevision> {
        let key = crate::identity(path)?;
        if let Some(previous) = self.overlays.get(&key)
            && previous.source.text() == text
        {
            return Ok(previous.revision);
        }
        let snapshot = self.snapshot(&key, text);
        let revision = snapshot.revision;
        self.overlays.insert(key, snapshot);
        Ok(revision)
    }

    /// Closing a buffer reveals current disk contents, never the stale disk cache.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn close_overlay(&mut self, path: &Path) -> std::io::Result<()> {
        let key = crate::identity(path)?;
        if self.overlays.remove(&key).is_some() {
            self.disk.remove(&key);
            self.revision.advance();
        }
        Ok(())
    }

    /// Loads the current overlay or disk snapshot for `path`.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved or read.
    pub fn load(&mut self, path: &Path) -> std::io::Result<SourceSnapshot> {
        let key = crate::identity(path)?;
        if let Some(snapshot) = self.overlays.get(&key).or_else(|| self.disk.get(&key)) {
            return Ok(snapshot.clone());
        }
        let text = std::fs::read_to_string(&key)?;
        let snapshot = self.snapshot(&key, text);
        self.disk.insert(key, snapshot.clone());
        Ok(snapshot)
    }

    /// File-watcher hook. Missing sources are evicted so creation/deletion can
    /// invalidate graphs through their recorded lookup dependencies.
    ///
    /// # Errors
    ///
    /// Returns the filesystem error after evicting a missing or unreadable
    /// cached source.
    pub fn refresh(&mut self, path: &Path) -> std::io::Result<()> {
        let key = crate::identity(path)?;
        match std::fs::read_to_string(&key) {
            Ok(text) => {
                if self
                    .disk
                    .get(&key)
                    .is_none_or(|old| old.source.text() != text)
                {
                    let snapshot = self.snapshot(&key, text);
                    self.disk.insert(key, snapshot);
                }
                Ok(())
            }
            Err(error) => {
                if self.disk.remove(&key).is_some() {
                    self.revision.advance();
                }
                Err(error)
            }
        }
    }
}
