//! Interned source-file identities and their path lookup contract.

use std::collections::HashMap;
use std::fmt;
use std::fmt::{Debug, Display, Formatter};
use std::num::NonZeroU16;
use std::path::PathBuf;
use std::sync::{LazyLock, RwLock};

static INTERNER: LazyLock<RwLock<FileInterner>> = LazyLock::new(|| {
    RwLock::new(FileInterner {
        from_id: Vec::new(),
        to_id: HashMap::new(),
    })
});

struct FileInterner {
    from_id: Vec<FileRef>,
    to_id: HashMap<FileRef, FileId>,
}

type FileRef = &'static VirtualPath;

/// An absolute path in the virtual file system of a project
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

/// Identifier for a file,
///
/// Globally interned and thus cheap to copy, compare, and hash.
#[derive(Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct FileId(NonZeroU16);

impl FileId {
    /// Interns `path`, reusing the identity of an equal path.
    #[track_caller]
    pub fn new(path: impl Into<VirtualPath>) -> Self {
        // Check if the file is already in the interner.
        let path = path.into();
        let interner = INTERNER.read().unwrap();
        if let Some(&id) = interner.to_id.get(&path) {
            return id;
        }
        drop(interner);

        let mut interner = INTERNER.write().unwrap();
        // Another thread can publish this path after the read lock is released.
        // Recheck and allocate the identifier under the same exclusive lock.
        if let Some(&id) = interner.to_id.get(&path) {
            return id;
        }

        let num = u16::try_from(interner.from_id.len() + 1)
            .and_then(NonZeroU16::try_from)
            .expect("out of file ids");

        let id = FileId(num);
        let leaked = Box::leak(Box::new(path));

        interner.to_id.insert(leaked, id);
        interner.from_id.push(leaked);
        id
    }

    /// Create a fake file id for a virtual path.
    ///
    /// Always returns a new file id, no matter if the file is already in the interner.
    #[track_caller]
    pub fn fake(path: impl Into<VirtualPath>) -> Self {
        let mut interner = INTERNER.write().unwrap();
        let num = u16::try_from(interner.from_id.len() + 1)
            .and_then(NonZeroU16::try_from)
            .expect("out of file ids");

        let id = FileId(num);
        let leaked = Box::leak(Box::new(path.into()));
        interner.from_id.push(leaked);
        id
    }

    #[track_caller]
    /// Returns the interned path.
    pub fn path(&self) -> &'static VirtualPath {
        self.try_path().expect("file id not interned")
    }

    /// Returns the registered path, or `None` for an unknown ID/poisoned interner.
    pub fn try_path(&self) -> Option<&'static VirtualPath> {
        // Contention does not mean the identifier is absent. Diagnostics may
        // resolve paths while another thread interns a source file.
        let interner = INTERNER.read().ok()?;
        let id = usize::from(self.0.get() - 1);

        interner.from_id.get(id).copied()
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
            .map(|p| format!("{:?}", p))
            .unwrap_or_else(|| String::from("not interned"));
        write!(f, "FileId({id}, {path})", id = self.0.get())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc;
    use std::time::Duration;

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
            assert_eq!(id.path(), &VirtualPath::new(path));
            assert_eq!(*id, FileId::new(path));
            assert_eq!(*shared, results[0].2);
            assert_eq!(
                shared.path(),
                &VirtualPath::new("concurrently-interned-shared.cmps")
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
            path,
            Some(&VirtualPath::new("lookup-during-interning.cmps"))
        );
    }
}
