//! Project discovery, source snapshots, and module graphs for Compose tooling.
//!
//! Begin with [`Project`] to discover a package or direct-file target. Load its
//! sources through [`SourceStore`], then retain the resulting [`ModuleGraph`] as
//! the common input to resolution, checking, evaluation, and editor features.
//! [`SourceSnapshot`] lets an editor overlay unsaved text without changing the
//! files. This crate discovers and loads programs but never evaluates them.
//!
//! Every file is read through the host's [`Vfs`]: [`DiskFiles`] for the
//! platform file system, [`MemoryFiles`] for files held in memory, or the
//! host's own implementation. Paths are virtual paths; entry paths must be
//! absolute in the host's naming.
//!
//! # Example
//!
//! ```
//! use compose_project::{MemoryFiles, ModuleGraph, Project, SourceStore};
//! use std::path::Path;
//! use std::sync::Arc;
//!
//! # fn load() -> std::io::Result<()> {
//! let mut files = MemoryFiles::new();
//! files.insert("/app/main.cmps", "mod util;\nfn main() {}");
//! files.insert("/app/util.cmps", "pub fn helper() {}");
//! let mut sources = SourceStore::new(Arc::new(files));
//! let entry = Path::new("/app/main.cmps");
//! let project = Project::for_entry(sources.files(), entry)?;
//! let graph = ModuleGraph::build(&project, &mut sources, entry)?;
//! assert_eq!(graph.root().name, "root");
//! # Ok(())
//! # }
//! ```

mod discovery;
mod files;
mod graph;
mod sources;

pub use compose_syntax::{EntryKind, Vfs};
pub use discovery::{Project, Target, TargetKind};
pub use files::{DiskFiles, MemoryFiles};
pub use graph::{ModuleGraph, ModuleId, ModuleNode, ProjectDiagnostic};
pub use sources::{SourceRevision, SourceSnapshot, SourceStore};

use std::path::{Component, Path, PathBuf};

/// Normalizes `.` and `..` components without consulting any file system.
///
/// Identity beyond spelling, such as resolving links, is the host's
/// [`Vfs::canonical`](compose_syntax::Vfs::canonical).
pub(crate) fn lexical_path(path: &Path) -> PathBuf {
    let mut normalized = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                normalized.pop();
            }
            other => normalized.push(other.as_os_str()),
        }
    }
    normalized
}
