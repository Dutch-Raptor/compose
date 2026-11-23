//! Filesystem and terminal-backed [`World`](compose_library::World) for CLI commands.

use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_project::{DiskFiles, ModuleGraph, Project, SourceStore};
use compose_syntax::{FileId, Source};
use std::collections::HashMap;
use std::fmt::Debug;
use std::io::{Read, Write};
use std::path::Path;
use std::sync::Mutex;
use tap::Pipe;

pub(crate) struct SystemWorld {
    sources: Mutex<HashMap<FileId, Source>>,
    entrypoint: FileId,
    library: Library,
    project: Project,
    disk_sources: Mutex<SourceStore>,
    /// Origin of the monotonic clock this world reports.
    started: std::time::Instant,
}

impl Debug for SystemWorld {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SystemWorld")
            .field("entrypoint", &self.entrypoint)
            .field("root", &self.project.boundary)
            .pipe(|d| {
                if let Ok(sources) = self.sources.try_lock() {
                    d.field("sources", &sources)
                } else {
                    d.field("sources", &"<locked>")
                }
            })
            .finish()
    }
}

impl SystemWorld {
    /// Use the enclosing package boundary, or the entry's parent for direct files.
    pub(crate) fn from_file(path: impl AsRef<Path>) -> FileResult<Self> {
        let path = path.as_ref();
        let canonical = path
            .canonicalize()
            .map_err(|e| FileError::from_io(e, path))?;
        let absolute = std::path::absolute(path).map_err(|e| FileError::from_io(e, path))?;
        let project =
            Project::for_entry(&DiskFiles, &absolute).map_err(|e| FileError::from_io(e, path))?;
        let mut disk_sources = SourceStore::new(std::sync::Arc::new(DiskFiles));
        let source = disk_sources
            .load(&canonical)
            .map_err(|e| FileError::from_io(e, path))?
            .source;
        let entrypoint = source.id();

        let mut sources = HashMap::new();
        sources.insert(source.id(), source);

        Ok(Self {
            sources: Mutex::new(sources),
            entrypoint,
            library: Library::default(),
            project,
            disk_sources: Mutex::new(disk_sources),
            started: std::time::Instant::now(),
        })
    }

    pub(crate) fn entry_point_source(&self) -> FileResult<Source> {
        self.source(self.entrypoint)
    }

    pub(crate) fn module_graph(&self) -> FileResult<ModuleGraph> {
        let entry = self.entrypoint.path();
        let path = entry.as_path();
        ModuleGraph::build(&self.project, &mut self.disk_sources.lock().unwrap(), path)
            .map_err(|error| FileError::from_io(error, path))
    }

    fn get_or_read_from_disk(&self, file_id: FileId) -> FileResult<Source> {
        let mut sources = self.sources.lock().unwrap();
        if let Some(source) = sources.get(&file_id) {
            return Ok(source.clone());
        }

        let path = file_id.path();
        let path = path.as_path();
        let checked = self
            .project
            .checked_path(&DiskFiles, path)
            .map_err(|e| FileError::from_io(e, path))?;
        let source = self
            .disk_sources
            .lock()
            .unwrap()
            .load(&checked)
            .map_err(|e| FileError::from_io(e, path))?
            .source;
        sources.insert(file_id, source.clone());
        Ok(source)
    }
}

impl World for SystemWorld {
    fn now(&self) -> std::time::Duration {
        self.started.elapsed()
    }

    fn entry_point(&self) -> FileId {
        self.entrypoint
    }

    fn source(&self, file_id: FileId) -> FileResult<Source> {
        self.get_or_read_from_disk(file_id)
    }

    fn files(&self) -> &dyn compose_syntax::Vfs {
        &DiskFiles
    }

    fn library(&self) -> &Library {
        &self.library
    }

    fn write(
        &self,
        f: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        f(&mut std::io::stdout())
    }

    fn read(&self, f: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        f(&mut std::io::stdin())
    }

    fn name(&self, id: FileId) -> String {
        let path = id.path();
        path.0
            .strip_prefix(&self.project.boundary)
            .unwrap_or(&path.0)
            .display()
            .to_string()
    }
}
