//! Source fixtures with named `[[marker:source text]]` ranges.
//!
//! Markup is removed before rendering. Marker ranges allocate stable expression
//! IDs through the resolver's own table; tests never calculate byte offsets.

use compose_library::diag::{FileError, FileResult, write_diagnostics_to_string};
use compose_library::{Library, SourceDiagnostic, World};
use compose_resolve::ExprIdTable;
use compose_syntax::{FileId, Source, Span};
use compose_types::{Origin, OriginKind, TypingResult};
use std::collections::BTreeMap;

pub(crate) struct Fixture {
    source: Source,
    world: compose_test_support::TestWorld,
    library: Library,
    markers: BTreeMap<String, Origin>,
}

impl Fixture {
    /// Markers must be uniquely named, non-nested, and closed with `]]`.
    pub(crate) fn new(input: &str) -> Self {
        let file = FileId::fake("diagnostics.cmps");
        let mut text = String::new();
        let mut remaining = input;
        let mut markers = BTreeMap::new();
        let mut expressions = ExprIdTable::new();
        while let Some((before, marked_tail)) = remaining.split_once("[[") {
            text.push_str(before);
            let (marker, after) = marked_tail
                .split_once("]]")
                .expect("unclosed fixture marker");
            let (name, content) = marker
                .split_once(':')
                .expect("marker needs a name and content");
            assert!(
                !name.is_empty() && !content.contains("[["),
                "invalid or nested marker"
            );
            let start = text.len();
            text.push_str(content);
            let span = Span::fake(file, start..text.len());
            let origin = Origin::new(
                expressions.get_or_insert(span),
                span,
                OriginKind::Definition,
            );
            assert!(
                markers.insert(name.to_owned(), origin).is_none(),
                "duplicate fixture marker"
            );
            remaining = after;
        }
        text.push_str(remaining);
        let world = compose_test_support::TestWorld::builder()
            .entrypoint("diagnostics.cmps", compose_test_support::body(&text))
            .build()
            .expect("fixture");
        // Use the shared fixture identity for both direct unit origins and source tests.
        let new_file = world.entrypoint_src().id();
        for origin in markers.values_mut() {
            origin.span = Span::fake(new_file, origin.span.range().expect("marker range"));
        }
        Self {
            source: Source::new(new_file, text),
            world,
            library: Library::default(),
            markers,
        }
    }

    pub(crate) fn check(&self) -> CheckedFixture {
        self.check_with_contract(&compose_test_support::AnalysisContract::ordinary(
            compose_test_support::Stage::Check,
        ))
    }
    pub(crate) fn check_with_contract(
        &self,
        contract: &compose_test_support::AnalysisContract,
    ) -> CheckedFixture {
        let checked =
            compose_types::fixture::check_fixture(&self.world, contract).expect("fixture source");
        assert_eq!(
            checked.reached(),
            compose_test_support::Stage::Check,
            "{:?}",
            checked.frontend.stages
        );
        let report = checked.report.expect("reached checking");
        let diagnostics = report
            .source_diagnostics()
            .into_iter()
            .map(|d| self.world.map_diagnostic(d))
            .collect();
        CheckedFixture {
            report,
            diagnostics,
        }
    }

    pub(crate) fn origin(&self, marker: &str, kind: OriginKind) -> Origin {
        let mut origin = self
            .markers
            .get(marker)
            .expect("unknown fixture marker")
            .clone();
        origin.kind = kind;
        origin
    }

    pub(crate) fn assert_labels(
        &self,
        diagnostic: &SourceDiagnostic,
        primary: &str,
        supporting: &[&str],
    ) {
        assert_eq!(diagnostic.span, self.markers[primary].span);
        let actual: Vec<_> = diagnostic.labels.iter().map(|label| label.span).collect();
        let expected: Vec<_> = supporting
            .iter()
            .map(|name| self.markers[*name].span)
            .collect();
        assert_eq!(actual, expected);
    }

    pub(crate) fn render(&self, diagnostic: SourceDiagnostic) -> String {
        write_diagnostics_to_string(self, &[diagnostic], &[])
    }
}

/// Require exactly one emitted error and convert it through the real adapter.
pub(crate) fn only_diagnostic(result: &TypingResult) -> SourceDiagnostic {
    assert_eq!(result.diagnostics().len(), 1, "{:#?}", result.diagnostics());
    result
        .diagnostics()
        .as_slice()
        .first()
        .expect("one diagnostic")
        .to_source_diagnostic()
}

impl World for Fixture {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Tests never run programs, so they observe a fixed clock.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn entry_point(&self) -> FileId {
        self.source.id()
    }

    fn source(&self, id: FileId) -> FileResult<Source> {
        if id == self.source.id() {
            Ok(self.source.clone())
        } else {
            Err(FileError::NotFound(id.path().0.clone()))
        }
    }

    fn library(&self) -> &Library {
        &self.library
    }

    fn write(
        &self,
        _: &mut dyn FnMut(&mut dyn std::io::Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Ok(())
    }

    fn read(
        &self,
        _: &mut dyn FnMut(&mut dyn std::io::Read) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Ok(())
    }
}

pub(crate) struct CheckedFixture {
    report: compose_types::FileCheckResult,
    diagnostics: Vec<SourceDiagnostic>,
}
impl CheckedFixture {
    pub(crate) fn source_diagnostics(&self) -> Vec<SourceDiagnostic> {
        self.diagnostics.clone()
    }
}
impl std::ops::Deref for CheckedFixture {
    type Target = compose_types::FileCheckResult;
    fn deref(&self) -> &Self::Target {
        &self.report
    }
}
