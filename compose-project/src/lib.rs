//! Project discovery and source loading shared by compiler and editor consumers.
//! No operation in this crate evaluates Compose code.

mod discovery;
mod graph;
mod sources;

pub use discovery::{Project, Target, TargetKind};
pub use graph::{ModuleGraph, ModuleId, ModuleNode, ProjectDiagnostic};
pub use sources::{SourceSnapshot, SourceStore};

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
