//! Errors returned by CLI command dispatch.

use compose_library::diag::{EcoString, FileError};

#[derive(Debug)]
#[allow(
    dead_code,
    reason = "variants cover optional interactive and file command paths that are not present in every build"
)]
pub enum CliError {
    /// Interactive editor failure.
    Editor(EcoString),
    /// Operating-system I/O failure.
    Io(std::io::Error),
    /// Source or project file lookup failure.
    File(FileError),
    /// Diagnostic rendering failure.
    Diagnostic(compose_codespan_reporting::files::Error),
    /// Command completed after reporting invalid user input or source.
    Execution,
}

impl From<std::io::Error> for CliError {
    fn from(err: std::io::Error) -> Self {
        CliError::Io(err)
    }
}

impl From<FileError> for CliError {
    fn from(value: FileError) -> Self {
        CliError::File(value)
    }
}

impl From<compose_codespan_reporting::files::Error> for CliError {
    fn from(value: compose_codespan_reporting::files::Error) -> Self {
        Self::Diagnostic(value)
    }
}
