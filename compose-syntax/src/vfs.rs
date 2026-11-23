//! The file system a host supplies to Compose.
//!
//! Project discovery, module loading, and tooling read files only through
//! [`Vfs`], so a host decides where files live: on disk, in memory, or behind a
//! browser API. Paths passed to a `Vfs` are virtual paths. Only the host maps
//! them to real locations, if there are any.

use std::io;
use std::path::{Path, PathBuf};

/// What a virtual path names, when it names anything.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EntryKind {
    /// A readable file.
    File,
    /// A directory whose entries can be listed.
    Directory,
}

/// Read-only file access supplied by a host.
///
/// Implementations decide how paths map to storage and which spellings of a
/// path name the same file. Compose never touches the platform file system
/// except through this trait.
pub trait Vfs {
    /// Returns the stable identity of `path`: the one spelling every alias of the
    /// same file resolves to.
    ///
    /// Paths need not exist, so tools can name unsaved files. A host resolves the
    /// existing prefix and keeps the rest lexically.
    ///
    /// # Errors
    ///
    /// Returns an error when the host cannot resolve the path.
    fn canonical(&self, path: &Path) -> io::Result<PathBuf>;

    /// Reports whether `path` names a file, a directory, or nothing.
    ///
    /// # Errors
    ///
    /// Returns an error when the host cannot determine what the path names.
    fn kind(&self, path: &Path) -> io::Result<Option<EntryKind>>;

    /// Reads the file at `path` as UTF-8 text.
    ///
    /// # Errors
    ///
    /// Returns an error when the file is missing, unreadable, or not UTF-8.
    fn read(&self, path: &Path) -> io::Result<String>;

    /// Lists the entries of the directory at `path`, each as a full path.
    ///
    /// # Errors
    ///
    /// Returns an error when the directory is missing or cannot be listed.
    fn list(&self, path: &Path) -> io::Result<Vec<PathBuf>>;

    /// Reports whether `path` names a file.
    fn is_file(&self, path: &Path) -> bool {
        matches!(self.kind(path), Ok(Some(EntryKind::File)))
    }

    /// Reports whether `path` names a directory.
    fn is_dir(&self, path: &Path) -> bool {
        matches!(self.kind(path), Ok(Some(EntryKind::Directory)))
    }
}

/// A file system with no files, for hosts that never read any.
///
/// Every path is its own identity, nothing exists, and every read fails.
#[derive(Clone, Copy, Debug, Default)]
pub struct NoFiles;

impl Vfs for NoFiles {
    fn canonical(&self, path: &Path) -> io::Result<PathBuf> {
        Ok(path.to_path_buf())
    }

    fn kind(&self, _: &Path) -> io::Result<Option<EntryKind>> {
        Ok(None)
    }

    fn read(&self, path: &Path) -> io::Result<String> {
        Err(io::Error::new(
            io::ErrorKind::NotFound,
            format!(
                "{} is not available: this host has no files",
                path.display()
            ),
        ))
    }

    fn list(&self, path: &Path) -> io::Result<Vec<PathBuf>> {
        self.read(path).map(|_| Vec::new())
    }
}
