//! Filesystem and terminal-backed [`World`](compose_library::World) for CLI commands.

use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_project::{ModuleGraph, Project, SourceStore};
use compose_syntax::{FileId, Source};
use std::collections::HashMap;
use std::fmt::Debug;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use tap::Pipe;

pub struct SystemWorld {
    sources: Mutex<HashMap<FileId, Source>>,
    entrypoint: FileId,
    root: PathBuf,
    library: Library,
    project: Option<Project>,
    disk_sources: Mutex<SourceStore>,
}

impl Debug for SystemWorld {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // try to get the mutex lock

        f.debug_struct("SystemWorld")
            .field("entrypoint", &self.entrypoint)
            .field("root", &self.root)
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
    pub fn from_file(path: impl AsRef<Path>) -> FileResult<Self> {
        let path = path.as_ref();
        let canonical = path
            .canonicalize()
            .map_err(|e| FileError::from_io(e, path))?;
        let project = Project::for_entry(path).map_err(|e| FileError::from_io(e, path))?;
        let root = project.boundary.clone();

        // create a source from the file
        let mut disk_sources = SourceStore::default();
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
            root,
            library: Library::default(),
            project: Some(project),
            disk_sources: Mutex::new(disk_sources),
        })
    }

    pub fn from_str(text: &str) -> Self {
        let entrypoint = FileId::new("main.comp");
        let source = Source::new(entrypoint, text.to_string());
        let mut sources = HashMap::new();
        sources.insert(source.id(), source);

        Self {
            sources: Mutex::new(sources),
            entrypoint,
            root: PathBuf::new(),
            library: Library::default(),
            project: None,
            disk_sources: Mutex::new(SourceStore::default()),
        }
    }

    pub fn edit_source(&self, file_id: FileId, editor: impl FnOnce(&mut Source)) {
        let mut sources = self.sources.lock().unwrap();
        let source = sources.get_mut(&file_id).unwrap();
        editor(source);
    }

    pub fn entry_point_source(&self) -> FileResult<Source> {
        self.source(self.entrypoint)
    }

    pub fn module_graph(&self) -> FileResult<ModuleGraph> {
        let entry = self.entrypoint.path();
        let path = entry.as_path();
        let project = self.project.as_ref().ok_or_else(|| {
            FileError::Other(Some("program startup requires a file entry point".into()))
        })?;
        ModuleGraph::build(project, &mut self.disk_sources.lock().unwrap(), path)
            .map_err(|error| FileError::from_io(error, path))
    }

    pub fn get_or_read_from_disk(&self, file_id: FileId) -> FileResult<Source> {
        let mut sources = self.sources.lock().unwrap();
        if let Some(source) = sources.get(&file_id) {
            return Ok(source.clone());
        }

        // try to read from disk
        let path = file_id.path().as_path();
        let checked = match &self.project {
            Some(project) => project
                .checked_path(path)
                .map_err(|e| FileError::from_io(e, path))?,
            None => return Err(FileError::NotFound(path.clone())),
        };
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
    fn entry_point(&self) -> FileId {
        self.entrypoint
    }

    fn source(&self, file_id: FileId) -> FileResult<Source> {
        self.get_or_read_from_disk(file_id)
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
        id.path()
            .0
            .strip_prefix(&self.root)
            .unwrap_or(&id.path().0)
            .display()
            .to_string()
    }
}
