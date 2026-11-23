//! Boundary between Compose and an embedding host.
//!
//! Implement [`World`] to supply an entry source, additional files, a
//! [`Library`], files, program I/O, and a clock. The checker and evaluator keep
//! the host behind this interface, so filesystem, editor, test, and sandbox
//! environments can use the same language pipeline.

use crate::Library;
use crate::diag::FileResult;
use compose_codespan_reporting::files::Files;
use compose_syntax::{FileId, Source, Span, Vfs};
use std::io::{Read, Write};
use std::ops::Range;
use std::time::Duration;

/// Services supplied by the environment embedding Compose.
///
/// Implementations own source loading, the program entry point, the available
/// library, program I/O, and time. This keeps filesystem and stream policy outside
/// the language pipeline.
pub trait World {
    /// Configure suppression of advisory diagnostic codes for this compilation.
    fn diagnostic_policy(&self) -> crate::diag::DiagnosticPolicy {
        crate::diag::DiagnosticPolicy::default()
    }
    /// Returns the [`FileId`] of the entrypoint of the program.
    fn entry_point(&self) -> FileId;

    /// Returns the source identified by the given [`FileId`].
    ///
    /// # Errors
    ///
    /// Returns an error if the source cannot be located or loaded.
    fn source(&self, file_id: FileId) -> FileResult<Source>;

    /// Returns a reference to the standard library available to the program.
    fn library(&self) -> &Library;

    /// Returns the file system the host makes available.
    ///
    /// Hosts without files return [`NoFiles`](compose_syntax::NoFiles).
    fn files(&self) -> &dyn Vfs;

    /// Returns monotonic time elapsed since an origin the host chooses.
    ///
    /// Only differences between readings are meaningful. Hosts back this with
    /// whatever clock their platform offers, so Compose never reads one itself.
    fn now(&self) -> Duration;

    /// Provides write access to the program's output stream.
    ///
    /// The provided closure is given exclusive access to a writer
    /// for the duration of the call.
    fn write(
        &self,
        f: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()>;

    /// Provides read access to the program's input stream.
    ///
    /// The provided closure is given exclusive access to the reader
    /// for the duration of the call.
    fn read(&self, f: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()>;

    /// Provides read and write access to the program's input and output streams.
    ///
    /// The provided closure is given exclusive access to the reader and writer
    /// for the duration of the call.
    fn with_io(
        &self,
        f: &mut dyn FnMut(&mut dyn Read, &mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        self.read(&mut |r| self.write(&mut |w| f(r, w)))
    }

    /// Returns a human-readable name for the given file identifier.
    ///
    /// By default, this is derived from the file's path.
    fn name(&self, id: FileId) -> String {
        id.path().0.display().to_string()
    }

    /// Attempts to retrieve the source associated with the given span.
    ///
    /// This is primarily used for diagnostics and error reporting.
    fn related_source(&self, span: Span) -> Option<Source> {
        self.source(span.id()?).ok()
    }
}

pub struct SyntaxContext<'a> {
    pub world: &'a dyn World,
}

impl<'a> Files<'a> for &dyn World {
    type FileId = FileId;
    type Name = String;
    type Source = Source;

    fn name(
        &'a self,
        id: Self::FileId,
    ) -> Result<Self::Name, compose_codespan_reporting::files::Error> {
        Ok(World::name(*self, id))
    }

    fn source(
        &'a self,
        id: Self::FileId,
    ) -> Result<Self::Source, compose_codespan_reporting::files::Error> {
        World::source(*self, id).map_err(|_| compose_codespan_reporting::files::Error::FileMissing)
    }

    fn line_index(
        &'a self,
        id: Self::FileId,
        byte_index: usize,
    ) -> Result<usize, compose_codespan_reporting::files::Error> {
        let source = Files::source(self, id)?;
        Ok(source
            .line_starts()
            .binary_search(&byte_index)
            .unwrap_or_else(|next_line| next_line - 1))
    }

    fn line_range(
        &'a self,
        id: Self::FileId,
        line_index: usize,
    ) -> Result<Range<usize>, compose_codespan_reporting::files::Error> {
        let source = Files::source(self, id)?;
        let start = source.line_starts().get(line_index).copied().ok_or(
            compose_codespan_reporting::files::Error::LineTooLarge {
                given: line_index,
                max: source.line_starts().len(),
            },
        )?;

        let end = source
            .line_starts()
            .get(line_index + 1)
            .copied()
            .unwrap_or(source.text().len());

        Ok(start..end)
    }
}
