//! Formatter option discovery from package manifests and explicit paths.

use crate::{Error, Options};
use compose_syntax::Vfs;
use std::path::{Path, PathBuf};

/// Nearest enclosing package, without loading or validating its module graph.
pub fn package_directory(files: &dyn Vfs, path: &Path) -> Option<PathBuf> {
    let start = if files.is_dir(path) {
        path
    } else {
        path.parent()?
    };
    start
        .ancestors()
        .find(|dir| files.is_file(&dir.join("compose.toml")))
        .map(Path::to_path_buf)
}

/// Read formatter settings; empty manifests remain valid package markers.
///
/// # Errors
/// Returns a configuration error when the manifest cannot be read or parsed,
/// or formatter settings are unknown or invalid.
pub fn options_for_path(files: &dyn Vfs, path: &Path) -> Result<Options, Error> {
    let Some(directory) = package_directory(files, path) else {
        return Ok(Options::default());
    };
    let manifest = directory.join("compose.toml");
    let text = files
        .read(&manifest)
        .map_err(|e| Error::Configuration(format!("{}: {e}", manifest.display())))?;
    let table: toml::Table = text
        .parse()
        .map_err(|e| Error::Configuration(format!("{}: {e}", manifest.display())))?;
    let mut options = Options::default();
    if let Some(settings) = table.get("format") {
        let settings = settings
            .as_table()
            .ok_or_else(|| Error::Configuration("[format] must be a table".into()))?;
        for key in settings.keys() {
            if key != "max_width" {
                return Err(Error::Configuration(format!(
                    "unknown formatter setting: {key}"
                )));
            }
        }
        if let Some(value) = settings.get("max_width") {
            options.max_width = value
                .as_integer()
                .and_then(|n| usize::try_from(n).ok())
                .filter(|n| *n > 0)
                .ok_or_else(|| {
                    Error::Configuration("format.max_width must be a positive integer".into())
                })?;
        }
    }
    Ok(options)
}
