//! Revisioned file sources with optional in-memory editor overlays.

use compose_syntax::{FileId, FileTable, Source, Vfs};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// Monotonic version of source state observed by a [`SourceStore`].
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SourceRevision(u64);

/// Source of increasing revisions for one store.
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

/// File snapshots with editor overlays, read through the host's [`Vfs`].
///
/// Callers explicitly refresh changed files; completion queries can reuse
/// snapshots without reading files again.
#[derive(Clone)]
pub struct SourceStore {
    /// The host file system every snapshot is read from.
    files: Arc<dyn Vfs>,
    /// Identities of every source this store has named, released with it.
    identities: FileTable,
    /// Snapshots of saved files, keyed by identity.
    disk: HashMap<PathBuf, SourceSnapshot>,
    /// Unsaved editor text, which wins over saved files.
    overlays: HashMap<PathBuf, SourceSnapshot>,
    /// Revision of the most recent observed change.
    revision: RevisionClock,
}

impl std::fmt::Debug for SourceStore {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SourceStore")
            .field("disk", &self.disk)
            .field("overlays", &self.overlays)
            .field("revision", &self.revision)
            .finish_non_exhaustive()
    }
}

impl SourceStore {
    /// Creates an empty store that reads files through `files`.
    #[must_use]
    pub fn new(files: Arc<dyn Vfs>) -> Self {
        Self {
            files,
            identities: FileTable::new(),
            disk: HashMap::new(),
            overlays: HashMap::new(),
            revision: RevisionClock::default(),
        }
    }

    /// Returns the host file system this store reads from.
    #[must_use]
    pub fn files(&self) -> &dyn Vfs {
        &*self.files
    }

    /// Returns the identity of `path` for as long as this store lives.
    ///
    /// Hosts use it for sources they name themselves, such as untitled editor
    /// buffers, so those identities share the store's lifetime.
    pub fn intern(&mut self, path: impl Into<compose_syntax::VirtualPath>) -> FileId {
        self.identities.intern(path)
    }

    /// Returns a shared handle to the host file system, for building another
    /// store over the same files.
    #[must_use]
    pub fn files_handle(&self) -> Arc<dyn Vfs> {
        Arc::clone(&self.files)
    }

    /// Returns the latest source revision observed by this store.
    #[must_use]
    pub const fn revision(&self) -> SourceRevision {
        self.revision.current()
    }

    fn snapshot(&mut self, path: &Path, text: String) -> SourceSnapshot {
        SourceSnapshot {
            source: Source::new(self.identities.intern(path), text),
            revision: self.revision.advance(),
        }
    }

    /// Returns whether a saved file or editor overlay exists at `path`.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn contains(&self, path: &Path) -> std::io::Result<bool> {
        let key = self.files.canonical(path)?;
        Ok(self.overlays.contains_key(&key) || self.files.is_file(path))
    }

    /// Open-buffer text wins even when no file has been saved yet.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn set_overlay(&mut self, path: &Path, text: String) -> std::io::Result<SourceRevision> {
        let key = self.files.canonical(path)?;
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

    /// Closing a buffer reveals current file contents, never a stale snapshot.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved to a stable identity.
    pub fn close_overlay(&mut self, path: &Path) -> std::io::Result<()> {
        let key = self.files.canonical(path)?;
        if self.overlays.remove(&key).is_some() {
            self.disk.remove(&key);
            self.revision.advance();
        }
        Ok(())
    }

    /// Loads the current overlay or file snapshot for `path`.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved or read.
    pub fn load(&mut self, path: &Path) -> std::io::Result<SourceSnapshot> {
        let key = self.files.canonical(path)?;
        if let Some(snapshot) = self.overlays.get(&key).or_else(|| self.disk.get(&key)) {
            return Ok(snapshot.clone());
        }
        let text = self.files.read(&key)?;
        let snapshot = self.snapshot(&key, text);
        self.disk.insert(key, snapshot.clone());
        Ok(snapshot)
    }

    /// File-watcher hook. Missing sources are evicted so creation/deletion can
    /// invalidate graphs through their recorded lookup dependencies.
    ///
    /// # Errors
    ///
    /// Returns the read error after evicting a missing or unreadable cached
    /// source.
    pub fn refresh(&mut self, path: &Path) -> std::io::Result<()> {
        let key = self.files.canonical(path)?;
        match self.files.read(&key) {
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
