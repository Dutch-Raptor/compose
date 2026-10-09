//! Package-boundary discovery and executable target enumeration.

use std::collections::HashSet;
use std::path::{Path, PathBuf};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TargetKind {
    Application,
    Example,
    Direct,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Target {
    pub entry: PathBuf,
    pub kind: TargetKind,
}

/// One exclusive ownership/loading boundary; each target has a separate root.
#[derive(Clone, Debug)]
pub struct Project {
    pub boundary: PathBuf,
    pub manifest: Option<PathBuf>,
}

impl Project {
    /// Discovers the package or direct-file boundary that owns `entry`.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved, escapes its package,
    /// or belongs to a tree containing nested packages.
    pub fn for_entry(entry: &Path) -> std::io::Result<Self> {
        // Locate ownership before resolving the entry itself: an entry symlink
        // cannot silently turn a package invocation into an outside direct file.
        let entry = crate::lexical_path(entry)?;
        let parent = entry
            .parent()
            .ok_or_else(|| std::io::Error::other("entry has no parent"))?;
        let mut manifests = parent
            .ancestors()
            .filter(|dir| dir.join("compose.toml").is_file());
        let package = manifests.next();
        if manifests.next().is_some() {
            return Err(std::io::Error::other(
                "nested Compose packages are not allowed",
            ));
        }
        let boundary = crate::identity(package.unwrap_or(parent))?;
        let project = Self {
            manifest: package.map(|dir| dir.join("compose.toml")),
            boundary,
        };
        project.checked_path(&entry)?;
        if project.manifest.is_some() {
            project.validate_packages()?;
        }
        Ok(project)
    }

    /// Resolve filesystem aliases before checking containment, also for overlays.
    ///
    /// # Errors
    ///
    /// Returns an error when the path cannot be resolved or escapes the project
    /// boundary.
    pub fn checked_path(&self, path: &Path) -> std::io::Result<PathBuf> {
        let canonical = crate::identity(path)?;
        if !canonical.starts_with(&self.boundary) {
            return Err(std::io::Error::other(format!(
                "source {} escapes project boundary {}",
                path.display(),
                self.boundary.display()
            )));
        }
        Ok(canonical)
    }

    fn validate_packages(&self) -> std::io::Result<()> {
        let mut pending = vec![self.boundary.clone()];
        let mut visited = HashSet::new();
        while let Some(dir) = pending.pop() {
            let canonical = dir.canonicalize()?;
            // Do not traverse aliases outside the package or directory cycles.
            if !canonical.starts_with(&self.boundary) || !visited.insert(canonical.clone()) {
                continue;
            }
            if canonical != self.boundary && dir.join("compose.toml").is_file() {
                return Err(std::io::Error::other(format!(
                    "nested Compose package at {}",
                    dir.display()
                )));
            }
            for entry in std::fs::read_dir(&dir)? {
                let entry = entry?;
                if entry.path().is_dir() {
                    pending.push(entry.path());
                }
            }
        }
        Ok(())
    }

    /// Deterministic conventional targets plus explicitly configured entry points.
    ///
    /// # Errors
    ///
    /// Returns an error when target discovery fails, a target escapes the
    /// project boundary, or example definitions compete for one name.
    pub fn targets(&self, additional: &[PathBuf]) -> std::io::Result<Vec<Target>> {
        let mut targets = Vec::new();
        let main = self.boundary.join("main.cmps");
        if main.is_file() {
            targets.push(Target {
                entry: self.checked_path(&main)?,
                kind: TargetKind::Application,
            });
        }
        let examples = self.boundary.join("examples");
        if examples.is_dir() {
            self.checked_path(&examples)?;
            let mut names = HashSet::new();
            for entry in std::fs::read_dir(examples)? {
                let path = entry?.path();
                let candidate =
                    if path.is_file() && path.extension().is_some_and(|ext| ext == "cmps") {
                        Some((path.file_stem().map(ToOwned::to_owned), path.clone()))
                    } else if path.is_dir() && path.join("main.cmps").is_file() {
                        Some((
                            path.file_name().map(ToOwned::to_owned),
                            path.join("main.cmps"),
                        ))
                    } else {
                        None
                    };
                if let Some((Some(name), path)) = candidate {
                    if !names.insert(name) {
                        return Err(std::io::Error::other(
                            "competing example target definitions",
                        ));
                    }
                    targets.push(Target {
                        entry: self.checked_path(&path)?,
                        kind: TargetKind::Example,
                    });
                }
            }
        }
        for path in additional {
            let entry = self.checked_path(path)?;
            if !targets.iter().any(|target| target.entry == entry) {
                targets.push(Target {
                    entry,
                    kind: TargetKind::Direct,
                });
            }
        }
        targets.sort_by(|a, b| a.entry.cmp(&b.entry));
        Ok(targets)
    }
}
