//! Project discovery, source snapshots, and module graphs for Compose tooling.
//!
//! Begin with [`Project`] to discover a package or direct-file target. Load its
//! sources through [`SourceStore`], then retain the resulting [`ModuleGraph`] as
//! the common input to resolution, checking, evaluation, and editor features.
//! [`SourceSnapshot`] lets an editor overlay unsaved text without changing the
//! filesystem. This crate discovers and loads programs but never evaluates them.
//!
//! # Example
//!
//! ```no_run
//! use compose_project::{ModuleGraph, Project, SourceStore};
//! use std::path::Path;
//!
//! # fn load() -> std::io::Result<()> {
//! let entry = Path::new("main.cmps");
//! let project = Project::for_entry(entry)?;
//! let mut sources = SourceStore::default();
//! let graph = ModuleGraph::build(&project, &mut sources, entry)?;
//! assert_eq!(graph.modules[0].name, "root");
//! # Ok(())
//! # }
//! ```

mod discovery;
mod graph;
mod sources;

pub use discovery::{Project, Target, TargetKind};
pub use graph::{ModuleGraph, ModuleId, ModuleNode, ProjectDiagnostic};
pub use sources::{SourceRevision, SourceSnapshot, SourceStore};

use std::path::{Component, Path, PathBuf};

/// Resolve aliases and junctions, including the existing prefix of an unsaved path.
pub(crate) fn identity(path: &Path) -> std::io::Result<PathBuf> {
    let normalized = lexical_path(path)?;
    let mut existing = normalized.as_path();
    let mut suffix = Vec::new();
    while !existing.try_exists()? {
        let name = existing.file_name().ok_or_else(|| {
            std::io::Error::other("source path has no existing filesystem ancestor")
        })?;
        suffix.push(name.to_owned());
        existing = existing
            .parent()
            .ok_or_else(|| std::io::Error::other("source path has no filesystem parent"))?;
    }
    let mut canonical = existing.canonicalize()?;
    for name in suffix.into_iter().rev() {
        canonical.push(name);
    }
    Ok(canonical)
}

pub(crate) fn lexical_path(path: &Path) -> std::io::Result<PathBuf> {
    let absolute = std::path::absolute(path)?;
    let mut normalized = PathBuf::new();
    for component in absolute.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                normalized.pop();
            }
            other => normalized.push(other.as_os_str()),
        }
    }
    Ok(normalized)
}
