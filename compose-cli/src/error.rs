//! Errors returned by CLI command dispatch.

use compose_library::diag::FileError;

#[derive(Debug)]
pub enum CliError {
    /// Operating-system I/O failure.
    Io(std::io::Error),
    /// Source or project file lookup failure.
    File(FileError),
    /// Diagnostic rendering failure.
    Diagnostic(compose_codespan_reporting::files::Error),
    /// Language-server session or transport failure.
    Lsp(String),
    /// Command completed after reporting invalid user input or source.
    Execution,
}

impl std::fmt::Display for CliError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Io(error) => error.fmt(formatter),
            Self::File(error) => error.fmt(formatter),
            Self::Diagnostic(error) => error.fmt(formatter),
            Self::Lsp(message) => write!(formatter, "language server: {message}"),
            Self::Execution => formatter.write_str("command failed"),
        }
    }
}

impl std::error::Error for CliError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(error) => Some(error),
            Self::File(error) => Some(error),
            Self::Diagnostic(error) => Some(error),
            Self::Lsp(_) | Self::Execution => None,
        }
    }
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
