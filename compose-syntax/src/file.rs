//! Source-file identities, the tables that own them, and path lookup.
//!
//! A [`FileTable`] hands out [`FileId`]s and holds them alive. Dropping the table
//! releases them, so a host running many sessions keeps only live files in the
//! shared identity space. See `docs/file-identity-design.md`.

use std::collections::{HashMap, VecDeque};
use std::fmt;
use std::fmt::{Debug, Display, Formatter};
use std::num::NonZeroU16;
use std::path::PathBuf;
use std::sync::{Arc, LazyLock, RwLock};

/// Process-wide identity space shared by every [`FileTable`].
static INTERNER: LazyLock<RwLock<FileInterner>> = LazyLock::new(|| {
    RwLock::new(FileInterner {
        slots: Vec::new(),
        to_id: HashMap::new(),
        free: VecDeque::new(),
    })
});

/// One live identity: its path and how many leases keep it alive.
struct Slot {
    /// Path the identity names.
    path: Arc<VirtualPath>,
    /// Leases held by tables; the slot is released when this reaches zero.
    leases: usize,
}

/// Live identities, indexed by identity number minus one.
struct FileInterner {
    /// Live slots; `None` marks a released number awaiting reuse.
    slots: Vec<Option<Slot>>,
    /// Identity of each interned path. Fresh identities are not listed.
    to_id: HashMap<Arc<VirtualPath>, FileId>,
    /// Released numbers, reused oldest first.
    free: VecDeque<NonZeroU16>,
}

impl FileInterner {
    /// Leases the shared identity of `path`, creating it when absent.
    fn lease_path(&mut self, path: VirtualPath) -> FileId {
        if let Some(&id) = self.to_id.get(&path) {
            self.retain(id);
            return id;
        }
        let path = Arc::new(path);
        let id = self.allocate(Arc::clone(&path));
        self.to_id.insert(path, id);
        id
    }

    /// Leases a new identity that path lookups never return.
    fn lease_fresh(&mut self, path: VirtualPath) -> FileId {
        self.allocate(Arc::new(path))
    }

    /// Places `path` in a free slot holding one lease.
    fn allocate(&mut self, path: Arc<VirtualPath>) -> FileId {
        let slot = Some(Slot { path, leases: 1 });
        if let Some(number) = self.free.pop_front() {
            self.slots[usize::from(number.get() - 1)] = slot;
            return FileId(number);
        }
        let number = u16::try_from(self.slots.len() + 1)
            .ok()
            .and_then(NonZeroU16::new)
            .expect("more than 65,535 source files are live at once");
        self.slots.push(slot);
        FileId(number)
    }

    /// Adds one lease to a live identity.
    fn retain(&mut self, id: FileId) {
        if let Some(Some(slot)) = self.slots.get_mut(id.index()) {
            slot.leases += 1;
        }
    }

    /// Drops one lease, releasing the identity when none remain.
    fn release(&mut self, id: FileId) {
        let Some(entry) = self.slots.get_mut(id.index()) else {
            return;
        };
        let Some(slot) = entry else {
            return;
        };
        slot.leases -= 1;
        if slot.leases > 0 {
            return;
        }
        let path = Arc::clone(&slot.path);
        *entry = None;
        if self.to_id.get(&path) == Some(&id) {
            self.to_id.remove(&path);
        }
        self.free.push_back(id.0);
    }
}

/// A path naming a source within a host's virtual file system.
#[derive(Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct VirtualPath(pub PathBuf);

impl<T> From<T> for VirtualPath
where
    T: Into<PathBuf>,
{
    fn from(value: T) -> Self {
        VirtualPath::new(value)
    }
}

impl VirtualPath {
    /// Create a new virtual path.
    pub fn new(path: impl Into<PathBuf>) -> Self {
        let path = path.into();
        Self(path)
    }

    /// Returns a user-facing path spelling.
    pub fn display(&self) -> String {
        self.0.display().to_string()
    }

    /// Borrows the underlying path buffer.
    pub fn as_path(&self) -> &PathBuf {
        &self.0
    }
}

impl Debug for VirtualPath {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        Display::fmt(&self.0.display(), f)
    }
}

/// Owner of the file identities one session uses.
///
/// Every identity the table hands out stays live until the table is dropped.
/// Clones share the identities and keep them live independently.
#[derive(Default)]
pub struct FileTable {
    /// Identities this table holds one lease on.
    leased: Vec<FileId>,
    /// Identities already interned through this table, by path.
    interned: HashMap<VirtualPath, FileId>,
}

impl FileTable {
    /// Creates a table holding no identities.
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns the identity of `path`, shared with every table that interned it.
    pub fn intern(&mut self, path: impl Into<VirtualPath>) -> FileId {
        let path = path.into();
        if let Some(&id) = self.interned.get(&path) {
            return id;
        }
        let id = INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .lease_path(path.clone());
        self.leased.push(id);
        self.interned.insert(path, id);
        id
    }

    /// Returns a new identity named `path` that no other source shares.
    ///
    /// Use it for synthetic text, such as formatter scratch sources, that must
    /// not be confused with a file of the same name.
    pub fn fresh(&mut self, path: impl Into<VirtualPath>) -> FileId {
        let id = INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .lease_fresh(path.into());
        self.leased.push(id);
        id
    }
}

impl Clone for FileTable {
    fn clone(&self) -> Self {
        let mut interner = INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for &id in &self.leased {
            interner.retain(id);
        }
        Self {
            leased: self.leased.clone(),
            interned: self.interned.clone(),
        }
    }
}

impl Drop for FileTable {
    fn drop(&mut self) {
        let mut interner = INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        for &id in &self.leased {
            interner.release(id);
        }
    }
}

impl Debug for FileTable {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        f.debug_struct("FileTable")
            .field("files", &self.leased.len())
            .finish()
    }
}

/// One lease on a live identity, released when dropped.
///
/// A [`Source`](crate::Source) holds one, so anything that keeps a source keeps
/// its identity's path resolvable.
pub(crate) struct Lease(FileId);

impl Lease {
    /// Adds a lease to `id`, which must be live.
    pub(crate) fn new(id: FileId) -> Self {
        INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(id);
        Self(id)
    }
}

impl Drop for Lease {
    fn drop(&mut self) {
        INTERNER
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .release(self.0);
    }
}

impl Debug for Lease {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        Debug::fmt(&self.0, f)
    }
}

/// Identifier for a live source file.
///
/// Cheap to copy, compare, and hash. Valid while the [`FileTable`] that issued it
/// is alive.
#[derive(Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct FileId(NonZeroU16);

impl FileId {
    /// Interns `path` for the rest of the process.
    ///
    /// The identity is never released. Tests use this; hosts use a [`FileTable`].
    #[cfg(any(test, feature = "testing"))]
    #[track_caller]
    pub fn new(path: impl Into<VirtualPath>) -> Self {
        let mut table = FileTable::new();
        let id = table.intern(path);
        // Keep the lease for the rest of the process.
        std::mem::forget(table);
        id
    }

    /// Creates a distinct identity for the rest of the process.
    ///
    /// The identity is never released. Tests use this; hosts use a [`FileTable`].
    #[cfg(any(test, feature = "testing"))]
    #[track_caller]
    pub fn fake(path: impl Into<VirtualPath>) -> Self {
        let mut table = FileTable::new();
        let id = table.fresh(path);
        // Keep the lease for the rest of the process.
        std::mem::forget(table);
        id
    }

    /// Returns the path of this live identity.
    ///
    /// # Panics
    ///
    /// Panics when the table that issued the identity has been dropped.
    #[track_caller]
    pub fn path(&self) -> Arc<VirtualPath> {
        self.try_path().expect("file id is not live")
    }

    /// Returns the path, or `None` when no live identity has this number.
    ///
    /// A released number is reused, so after release this may return the path of
    /// whichever identity took the number next.
    pub fn try_path(&self) -> Option<Arc<VirtualPath>> {
        // Contention does not mean the identifier is absent. Diagnostics may
        // resolve paths while another thread interns a source file.
        let interner = INTERNER.read().ok()?;
        interner
            .slots
            .get(self.index())?
            .as_ref()
            .map(|slot| Arc::clone(&slot.path))
    }

    /// Index of this identity's slot.
    fn index(self) -> usize {
        usize::from(self.0.get() - 1)
    }

    /// Extract the raw underlying number
    pub(crate) const fn into_raw(self) -> NonZeroU16 {
        self.0
    }
    /// Create a FileId from a raw NonZeroU16
    pub(crate) const fn from_raw(raw: NonZeroU16) -> Self {
        Self(raw)
    }
}

impl Debug for FileId {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        let path = self
            .try_path()
            .map_or_else(|| String::from("released"), |p| format!("{p:?}"));
        write!(f, "FileId({id}, {path})", id = self.0.get())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc;
    use std::time::Duration;

    /// Asserts that `id` no longer names `path`.
    ///
    /// Tests on other threads may already have reused the released number, so the
    /// identity can name another path, but never its own.
    #[track_caller]
    fn assert_released(id: FileId, path: &str) {
        assert_ne!(id.try_path().as_deref(), Some(&VirtualPath::new(path)));
    }

    #[test]
    fn concurrent_interning_preserves_unique_paths_and_shared_identity() {
        let barrier = std::sync::Barrier::new(16);
        let results = std::thread::scope(|scope| {
            let handles: Vec<_> = (0..16)
                .map(|index| {
                    let barrier = &barrier;
                    scope.spawn(move || {
                        let path = format!("concurrently-interned-{index}.cmps");
                        barrier.wait();
                        let id = FileId::new(path.clone());
                        let shared = FileId::new("concurrently-interned-shared.cmps");
                        (path, id, shared)
                    })
                })
                .collect();
            handles
                .into_iter()
                .map(|handle| handle.join().unwrap())
                .collect::<Vec<_>>()
        });
        for (path, id, shared) in &results {
            assert_eq!(*id.path(), VirtualPath::new(path));
            assert_eq!(*id, FileId::new(path));
            assert_eq!(*shared, results[0].2);
            assert_eq!(
                *shared.path(),
                VirtualPath::new("concurrently-interned-shared.cmps")
            );
        }
    }

    #[test]
    fn path_lookup_waits_for_concurrent_interning() {
        let id = FileId::fake("lookup-during-interning.cmps");
        let writer = INTERNER.write().unwrap();
        let (sender, receiver) = mpsc::channel();
        let lookup = std::thread::spawn(move || sender.send(id.try_path()).unwrap());
        let early = receiver.recv_timeout(Duration::from_millis(100));
        drop(writer);
        let path = early.unwrap_or_else(|_| receiver.recv().unwrap());
        lookup.join().unwrap();
        assert_eq!(
            path.as_deref(),
            Some(&VirtualPath::new("lookup-during-interning.cmps"))
        );
    }

    #[test]
    fn dropping_a_table_releases_its_identities() {
        let path = "released-with-its-table.cmps";
        let mut table = FileTable::new();
        let id = table.intern(path);
        assert_eq!(table.intern(path), id);
        let fresh = table.fresh(path);
        assert_ne!(fresh, id);
        drop(table);
        assert_released(id, path);
        assert_released(fresh, path);
    }

    #[test]
    fn a_shared_path_lives_until_its_last_table_drops() {
        let path = "shared-between-tables.cmps";
        let mut first = FileTable::new();
        let mut second = FileTable::new();
        let id = first.intern(path);
        assert_eq!(second.intern(path), id);
        drop(first);
        assert_eq!(*id.path(), VirtualPath::new(path));
        let copy = second.clone();
        drop(second);
        assert_eq!(*id.path(), VirtualPath::new(path));
        drop(copy);
        assert_released(id, path);
    }

    #[test]
    fn a_source_keeps_its_identity_after_the_table_drops() {
        let mut table = FileTable::new();
        let id = table.intern("kept-by-its-source.cmps");
        let source = crate::Source::new(id, String::new());
        drop(table);
        assert_eq!(*id.path(), VirtualPath::new("kept-by-its-source.cmps"));
        drop(source);
        assert_released(id, "kept-by-its-source.cmps");
    }

    #[test]
    fn released_numbers_are_reused_instead_of_exhausting_identities() {
        for round in 0..70_000 {
            let mut table = FileTable::new();
            table.fresh(format!("scratch-{round}.cmps"));
        }
    }
}
