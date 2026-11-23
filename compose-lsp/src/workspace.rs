//! File-buffer lifecycle and target discovery for editor program analysis.
use compose_project::SourceStore;
use compose_syntax::Vfs;
use lsp_types::Uri;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;

/// Open editor buffers and their shared project source overlays.
pub(crate) struct Workspace {
    /// Source cache shared by every module graph built for this workspace.
    pub(crate) sources: SourceStore,
    /// Filesystem paths retained for currently open file-backed buffers.
    open_paths: HashMap<Uri, PathBuf>,
}

impl Workspace {
    /// Creates an empty workspace reading saved files through `files`.
    pub(crate) fn new(files: Arc<dyn Vfs>) -> Self {
        Self {
            sources: SourceStore::new(files),
            open_paths: HashMap::new(),
        }
    }

    /// Returns the host file system saved files are read from.
    pub(crate) fn files(&self) -> &dyn Vfs {
        self.sources.files()
    }

    /// Builds a document from the best project graph containing its current source.
    pub(crate) fn document(
        &mut self,
        uri: Uri,
        version: i32,
        text: String,
        library: &compose_library::Library,
    ) -> Result<crate::analysis::Document, Box<dyn std::error::Error + Send + Sync>> {
        use compose_project::{ModuleGraph, Project};
        self.update(&uri, &text)?;
        if let Some(path) = self.open_paths.get(&uri).cloned()
            && self.is_file(&uri)
        {
            let project = Project::for_entry(self.sources.files(), &path)?;
            let current = self.sources.load(&path)?.source;
            let mut targets = project.targets(self.sources.files(), &[])?;
            if targets.is_empty() {
                targets.push(compose_project::Target {
                    entry: path,
                    kind: compose_project::TargetKind::Direct,
                });
            }
            for target in targets {
                let graph = ModuleGraph::build(&project, &mut self.sources, &target.entry)?;
                if graph
                    .modules()
                    .any(|(_, module)| module.source.id() == current.id())
                {
                    return Ok(crate::analysis::Document::linked(
                        uri, version, current, &graph, library,
                    )?);
                }
            }
        }
        let id = self.sources.intern(uri.as_str());
        Ok(crate::analysis::Document::new(
            id, uri, version, text, library,
        )?)
    }

    /// Reports whether a URI has a file path or enclosing package marker.
    pub(crate) fn is_file(&self, uri: &Uri) -> bool {
        self.open_paths.get(uri).is_some_and(|path| {
            let files = self.sources.files();
            files.is_file(path)
                || path
                    .ancestors()
                    .any(|dir| files.is_file(&dir.join("compose.toml")))
        })
    }

    /// Updates the overlay for a file-backed open document.
    pub(crate) fn update(&mut self, uri: &Uri, text: &str) -> std::io::Result<()> {
        // Remember the path across deletion/rename events while a buffer is open.
        let path = self.open_paths.get(uri).cloned().or_else(|| file_path(uri));
        if let Some(path) = path {
            self.sources.set_overlay(&path, text.to_owned())?;
            self.open_paths.insert(uri.clone(), path);
        }
        Ok(())
    }

    /// Closes an open document and removes its source overlay.
    pub(crate) fn close(&mut self, uri: &Uri) -> std::io::Result<()> {
        if let Some(path) = self.open_paths.remove(uri) {
            self.sources.close_overlay(&path)?;
        }
        Ok(())
    }
}

/// URI escaping is not filesystem escaping: decode UTF-8 percent escapes but
/// never form-url-decode `+`. Virtual/unsupported URIs must not trigger disk I/O.
pub(crate) fn file_path(uri: &Uri) -> Option<PathBuf> {
    let text = uri.as_str();
    if !text.get(..5)?.eq_ignore_ascii_case("file:") {
        return None;
    }
    let rest = &text[5..];
    if rest.contains(['?', '#']) {
        return None;
    }
    let (authority, path) = if let Some(rest) = rest.strip_prefix("//") {
        let index = rest.find('/')?;
        (&rest[..index], &rest[index..])
    } else {
        ("", rest)
    };
    if !path.starts_with('/') {
        return None;
    }
    let mut decoded = Vec::new();
    let bytes = path.as_bytes();
    let mut index = 0;
    while index < bytes.len() {
        if bytes[index] == b'%' {
            let high = (*bytes.get(index + 1)? as char).to_digit(16)?;
            let low = (*bytes.get(index + 2)? as char).to_digit(16)?;
            decoded.push(u8::try_from(high * 16 + low).ok()?);
            index += 3;
        } else {
            decoded.push(bytes[index]);
            index += 1;
        }
    }
    let path = String::from_utf8(decoded).ok()?;
    if path.contains('\0') {
        return None;
    }
    let local = authority.is_empty() || authority.eq_ignore_ascii_case("localhost");
    #[cfg(windows)]
    {
        if !local {
            if authority.contains([':', '@', '%', '\\']) {
                return None;
            }
            return Some(PathBuf::from(format!(
                "\\\\{authority}{}",
                path.replace('/', "\\")
            )));
        }
        let path = if path.as_bytes().get(2) == Some(&b':') {
            &path[1..]
        } else {
            &path
        };
        let path = PathBuf::from(path);
        path.is_absolute().then_some(path)
    }
    #[cfg(not(windows))]
    {
        local.then(|| PathBuf::from(path))
    }
}

/// Encodes an absolute filesystem path as an LSP file URI.
pub(crate) fn file_uri(path: &std::path::Path) -> Option<Uri> {
    let path = path.to_str()?.replace('\\', "/");
    let path = path.strip_prefix("//?/UNC/").map_or_else(
        || path.strip_prefix("//?/").unwrap_or(&path).to_owned(),
        |path| format!("//{path}"),
    );
    let mut encoded = String::new();
    for byte in path.bytes() {
        if byte.is_ascii_alphanumeric() || b"/-._~:".contains(&byte) {
            encoded.push(char::from(byte));
        } else {
            use std::fmt::Write;
            write!(&mut encoded, "%{byte:02X}").ok()?;
        }
    }
    let uri = if encoded.starts_with("//") {
        format!("file:{encoded}")
    } else if encoded.starts_with('/') {
        format!("file://{encoded}")
    } else {
        format!("file:///{encoded}")
    };
    uri.parse().ok()
}

#[cfg(test)]
#[allow(
    clippy::unwrap_used,
    reason = "URI literals and temporary fixture setup are required to succeed"
)]
mod tests {
    use super::*;

    #[test]
    fn file_uri_round_trips_escaped_paths() {
        #[cfg(windows)]
        let path = std::path::Path::new("C:/work/café +#.cmps");
        #[cfg(not(windows))]
        let path = std::path::Path::new("/work/café +#.cmps");
        let uri = file_uri(path).unwrap();
        assert_eq!(file_path(&uri).unwrap(), path);
        assert!(uri.as_str().contains("caf%C3%A9%20%2B%23.cmps"));
    }

    #[test]
    fn virtual_uris_never_access_filesystem() {
        assert!(file_path(&"untitled:example".parse().unwrap()).is_none());
        assert!(file_path(&"https://example.com/main.cmps".parse().unwrap()).is_none());
        let mut workspace = Workspace::new(Arc::new(compose_project::DiskFiles));
        workspace
            .update(&"untitled:example".parse().unwrap(), "fn main() {}")
            .unwrap();
        assert_eq!(
            workspace.sources.revision(),
            compose_project::SourceRevision::default()
        );
    }

    #[cfg(windows)]
    #[test]
    fn windows_file_uris_decode_unicode_spaces_and_preserve_plus() {
        let uri = "file:///C:/work/caf%C3%A9%20+%23.cmps".parse().unwrap();
        assert_eq!(file_path(&uri), Some(PathBuf::from("C:/work/café +#.cmps")));
        let uri = "file://localhost/C:/work/main.cmps".parse().unwrap();
        assert_eq!(file_path(&uri), Some(PathBuf::from("C:/work/main.cmps")));
        let uri = "file://server/share/main.cmps".parse().unwrap();
        assert_eq!(
            file_path(&uri),
            Some(PathBuf::from(r"\\server\share\main.cmps"))
        );
    }

    #[cfg(unix)]
    #[test]
    fn unix_file_uris_decode_unicode_and_preserve_plus() {
        let uri = "file:///work/caf%C3%A9%20+.cmps".parse().unwrap();
        assert_eq!(file_path(&uri), Some(PathBuf::from("/work/café +.cmps")));
    }

    #[test]
    fn queries_and_nul_paths_are_not_files() {
        assert!(file_path(&"file:///work/main.cmps?query".parse().unwrap()).is_none());
        assert!(file_path(&"file:///work/main.cmps#fragment".parse().unwrap()).is_none());
        assert!(file_path(&"file:///work/%00.cmps".parse().unwrap()).is_none());
        assert!(file_path(&"file:///work/%FF.cmps".parse().unwrap()).is_none());
    }

    #[test]
    fn imported_buffer_updates_and_close_are_visible_to_shared_graphs() {
        use compose_project::{ModuleGraph, Project};
        let directory =
            std::env::temp_dir().join(format!("compose-lsp-overlay-test-{}", std::process::id()));
        std::fs::create_dir(&directory).unwrap();
        let entry = directory.join("main.cmps");
        let child = directory.join("child.cmps");
        std::fs::write(&entry, "mod child; fn main() {}").unwrap();
        std::fs::write(&child, "fn saved() {}").unwrap();
        let raw = child.to_string_lossy().replace('\\', "/");
        let path: String = raw
            .bytes()
            .map(|byte| {
                if byte.is_ascii_alphanumeric() || b"/:._-".contains(&byte) {
                    char::from(byte).to_string()
                } else {
                    format!("%{byte:02X}")
                }
            })
            .collect();
        #[cfg(windows)]
        let uri: Uri = format!("file:///{path}").parse().unwrap();
        #[cfg(not(windows))]
        let uri: Uri = format!("file://{path}").parse().unwrap();
        let mut workspace = Workspace::new(Arc::new(compose_project::DiskFiles));
        let project = Project::for_entry(workspace.files(), &entry).unwrap();
        workspace.update(&uri, "fn unsaved() {}").unwrap();
        let first = ModuleGraph::build(&project, &mut workspace.sources, &entry).unwrap();
        let first_child = first.modules().nth(1).unwrap().1;
        assert_eq!(first_child.source.text(), "fn unsaved() {}");
        workspace.update(&uri, "fn edited() {}").unwrap();
        let edited = ModuleGraph::build(&project, &mut workspace.sources, &entry).unwrap();
        let edited_child = edited.modules().nth(1).unwrap().1;
        assert_eq!(edited_child.source.text(), "fn edited() {}");
        assert!(edited_child.revision > first_child.revision);
        workspace.close(&uri).unwrap();
        let closed = ModuleGraph::build(&project, &mut workspace.sources, &entry).unwrap();
        assert_eq!(
            closed.modules().nth(1).unwrap().1.source.text(),
            "fn saved() {}"
        );
        std::fs::remove_dir_all(directory).unwrap();
    }
}
