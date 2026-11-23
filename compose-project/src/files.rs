//! File systems a host can hand to [`SourceStore`](crate::SourceStore).
//!
//! [`DiskFiles`] serves the platform file system for the CLI and language
//! server. [`MemoryFiles`] serves files held in memory, for browsers, tests, and
//! other hosts without a disk.

use compose_syntax::{EntryKind, Vfs};
use std::collections::BTreeMap;
use std::io;
use std::path::{Component, Path, PathBuf};

/// The platform file system.
///
/// Identities resolve symbolic links, junctions, and relative spellings, so two
/// names for one file share a source. Paths that do not exist yet keep their
/// unresolved suffix, which lets editors name unsaved files.
#[derive(Clone, Copy, Debug, Default)]
pub struct DiskFiles;

impl Vfs for DiskFiles {
    fn canonical(&self, path: &Path) -> io::Result<PathBuf> {
        let normalized = crate::lexical_path(&std::path::absolute(path)?);
        let mut existing = normalized.as_path();
        let mut suffix = Vec::new();
        while !existing.try_exists()? {
            let name = existing.file_name().ok_or_else(|| {
                io::Error::other("source path has no existing filesystem ancestor")
            })?;
            suffix.push(name.to_owned());
            existing = existing
                .parent()
                .ok_or_else(|| io::Error::other("source path has no filesystem parent"))?;
        }
        let mut canonical = existing.canonicalize()?;
        for name in suffix.into_iter().rev() {
            canonical.push(name);
        }
        Ok(canonical)
    }

    fn kind(&self, path: &Path) -> io::Result<Option<EntryKind>> {
        match std::fs::metadata(path) {
            Ok(metadata) if metadata.is_dir() => Ok(Some(EntryKind::Directory)),
            Ok(metadata) if metadata.is_file() => Ok(Some(EntryKind::File)),
            Ok(_) => Ok(None),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
            Err(error) => Err(error),
        }
    }

    fn read(&self, path: &Path) -> io::Result<String> {
        std::fs::read_to_string(path)
    }

    fn list(&self, path: &Path) -> io::Result<Vec<PathBuf>> {
        std::fs::read_dir(path)?
            .map(|entry| entry.map(|entry| entry.path()))
            .collect()
    }
}

/// Files held in memory, keyed by normalized virtual path.
///
/// Directories exist implicitly as the ancestors of stored files. A path's
/// identity is its lexical normalization, since memory has no aliases.
#[derive(Clone, Debug, Default)]
pub struct MemoryFiles {
    /// File contents by normalized path.
    files: BTreeMap<PathBuf, String>,
}

impl MemoryFiles {
    /// Creates an empty file system.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Stores `text` at `path`, replacing any previous contents.
    pub fn insert(&mut self, path: impl AsRef<Path>, text: impl Into<String>) {
        self.files
            .insert(crate::lexical_path(path.as_ref()), text.into());
    }

    /// Removes the file at `path`, returning its contents if it existed.
    pub fn remove(&mut self, path: impl AsRef<Path>) -> Option<String> {
        self.files.remove(&crate::lexical_path(path.as_ref()))
    }

    /// Returns whether `directory` is a strict ancestor of a stored file.
    fn contains_directory(&self, directory: &Path) -> bool {
        self.files
            .keys()
            .any(|file| file != directory && file.starts_with(directory))
    }
}

impl Vfs for MemoryFiles {
    fn canonical(&self, path: &Path) -> io::Result<PathBuf> {
        Ok(crate::lexical_path(path))
    }

    fn kind(&self, path: &Path) -> io::Result<Option<EntryKind>> {
        let path = crate::lexical_path(path);
        Ok(if self.files.contains_key(&path) {
            Some(EntryKind::File)
        } else if self.contains_directory(&path) {
            Some(EntryKind::Directory)
        } else {
            None
        })
    }

    fn read(&self, path: &Path) -> io::Result<String> {
        self.files
            .get(&crate::lexical_path(path))
            .cloned()
            .ok_or_else(|| {
                io::Error::new(
                    io::ErrorKind::NotFound,
                    format!("{} not found", path.display()),
                )
            })
    }

    fn list(&self, path: &Path) -> io::Result<Vec<PathBuf>> {
        let directory = crate::lexical_path(path);
        if !self.contains_directory(&directory) {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("{} is not a directory", path.display()),
            ));
        }
        let mut entries: Vec<PathBuf> = self
            .files
            .keys()
            .filter_map(|file| {
                let rest = file.strip_prefix(&directory).ok()?;
                let Component::Normal(first) = rest.components().next()? else {
                    return None;
                };
                Some(directory.join(first))
            })
            .collect();
        entries.dedup();
        Ok(entries)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn memory_files_imply_their_directories() {
        let mut files = MemoryFiles::new();
        files.insert("/project/main.cmps", "fn main() {}");
        files.insert("/project/util/mod.cmps", "");
        files.insert("/project/util/deep/leaf.cmps", "");
        assert_eq!(
            files.kind(Path::new("/project/./util/../main.cmps")).ok(),
            Some(Some(EntryKind::File))
        );
        assert_eq!(
            files.kind(Path::new("/project/util")).ok(),
            Some(Some(EntryKind::Directory))
        );
        assert_eq!(files.kind(Path::new("/project/missing")).ok(), Some(None));
        assert_eq!(
            files.list(Path::new("/project")).ok(),
            Some(vec![
                PathBuf::from("/project/main.cmps"),
                PathBuf::from("/project/util"),
            ])
        );
        assert!(files.read(Path::new("/project/util")).is_err());
    }
}
