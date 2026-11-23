#![doc = include_str!("../README.md")]
use compose_library::diag::{DiagnosticPolicy, FileError, FileResult, SourceDiagnostic};
use compose_library::{Library, World};
use compose_project::{MemoryFiles, ModuleGraph, Project, SourceStore};
use compose_syntax::ast::AstNode;
use compose_syntax::{FileId, Fix, FixDisplay, Patch, Source, Span};
use std::collections::BTreeMap;
use std::io::{Cursor, Read, Write};
use std::path::{Component, Path, PathBuf};
use std::sync::{Arc, Mutex};

/// Name of the generated function that contains a body fixture.
///
/// Later analysis stages may use this name to invoke the fixture. Authored code
/// must not define an item with this reserved name.
pub const BODY_FUNCTION: &str = "__compose_snippet";

compose_utils::define_id! {
    struct FixtureId;
}

/// Returns a fresh in-memory project directory for one fixture.
///
/// Fixtures never touch the disk; distinct directories keep their sources'
/// identities apart within the process.
fn fixture_boundary() -> std::io::Result<PathBuf> {
    static IDS: compose_utils::id::AtomicIdAllocator<FixtureId> =
        compose_utils::id::AtomicIdAllocator::new();
    Ok(PathBuf::from(format!(
        "/compose-fixture-{}",
        IDS.allocate()
    )))
}

/// Creates the empty in-memory store fixture sources are installed into.
fn fixture_store() -> SourceStore {
    SourceStore::new(Arc::new(MemoryFiles::new()))
}

/// Furthest production pipeline stage a fixture is expected to reach.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Stage {
    /// Parse source and collect syntax diagnostics.
    Parse,
    /// Resolve names after parsing succeeds or satisfies a recovery contract.
    Resolve,
    /// Type-check the resolved program.
    Check,
    /// Execute a statically valid program.
    Run,
}

impl Stage {
    /// Parses the lowercase metadata spelling of a pipeline stage.
    ///
    /// Returns `None` for unknown spellings rather than choosing a default.
    #[must_use]
    pub fn parse(name: &str) -> Option<Self> {
        match name {
            "parse" => Some(Self::Parse),
            "resolve" => Some(Self::Resolve),
            "check" => Some(Self::Check),
            "run" => Some(Self::Run),
            _ => None,
        }
    }
}

/// Recovery declares the exact errors expected at preceding stages.
#[derive(Clone, Debug)]
pub struct AnalysisContract {
    /// Stage whose result the test or documentation example intends to inspect.
    pub target: Stage,
    /// Exact diagnostic-code multiset accepted from each preceding stage.
    pub upstream: BTreeMap<Stage, Vec<String>>,
}
impl AnalysisContract {
    /// Requires every stage before `target` to complete without errors.
    #[must_use]
    pub const fn ordinary(target: Stage) -> Self {
        Self {
            target,
            upstream: BTreeMap::new(),
        }
    }
    /// Permits exactly `codes` at an upstream analysis stage.
    ///
    /// # Panics
    ///
    /// Panics when `stage` is not before the target, when the target is
    /// execution, or when an expectation for `stage` already exists. Recovery
    /// is analysis-only: statically invalid programs are never executed.
    #[must_use]
    pub fn recovering(
        mut self,
        stage: Stage,
        codes: impl IntoIterator<Item = impl Into<String>>,
    ) -> Self {
        assert!(
            stage < self.target && self.target != Stage::Run,
            "recovery is for later analysis, never execution"
        );
        assert!(
            self.upstream
                .insert(stage, codes.into_iter().map(Into::into).collect())
                .is_none(),
            "duplicate upstream expectation"
        );
        self
    }
    /// Returns whether `errors` exactly match the contract for `stage`.
    ///
    /// Comparison is order-independent and includes duplicate codes. Uncoded
    /// diagnostics are represented by the literal `"<uncoded>"`.
    #[must_use]
    pub fn accepts(&self, stage: Stage, errors: &[SourceDiagnostic]) -> bool {
        let mut actual: Vec<_> = errors
            .iter()
            .map(|d| d.code.map_or("<uncoded>", |c| c.code).to_owned())
            .collect();
        let mut expected = self.upstream.get(&stage).cloned().unwrap_or_default();
        actual.sort();
        expected.sort();
        actual == expected
    }
}

/// Authored source form accepted for a fixture entrypoint.
#[derive(Clone, Debug)]
pub enum FixtureSource {
    /// Complete module source, analysed without generated syntax.
    Module(String),
    /// Statements/items placed in a generated function with a declared result.
    Body {
        /// Statements and local items authored inside the generated function.
        text: String,
        /// Compose return-type annotation applied to the generated function.
        returns: String,
    },
}

/// Creates a body fixture with the default Unit (`()`) return contract.
pub fn body(text: impl Into<String>) -> FixtureSource {
    FixtureSource::Body {
        text: text.into(),
        returns: "()".into(),
    }
}

/// Creates a complete module fixture.
pub fn module(text: impl Into<String>) -> FixtureSource {
    FixtureSource::Module(text.into())
}

impl FixtureSource {
    /// Sets the declared return type of a body fixture.
    ///
    /// The string must parse as exactly one Compose type; [`TestWorldBuilder::build`]
    /// rejects invalid contracts.
    ///
    /// # Panics
    ///
    /// Panics when called on module source, which declares its own functions.
    #[must_use]
    pub fn returns(mut self, ty: impl Into<String>) -> Self {
        assert!(
            matches!(self, Self::Body { .. }),
            "a module fixture declares its own return types"
        );
        if let Self::Body { returns, .. } = &mut self {
            *returns = ty.into();
        }
        self
    }
}

impl From<&str> for FixtureSource {
    fn from(text: &str) -> Self {
        module(text)
    }
}
impl From<String> for FixtureSource {
    fn from(text: String) -> Self {
        module(text)
    }
}

/// Bidirectional byte provenance. Expression IDs remain owned by analysis.
#[derive(Clone, Debug)]
pub struct SourceMap {
    /// Source text supplied by the fixture author.
    pub authored: Source,
    /// Module source consumed by production analysis.
    pub generated: Source,
    body_range: Option<std::ops::Range<usize>>,
}

impl SourceMap {
    /// Maps an authored span into generated analysis coordinates.
    ///
    /// Returns `None` for a different file, a detached span, or an invalid UTF-8
    /// byte range. Module fixtures map identically.
    #[must_use]
    pub fn generated_span(&self, span: Span) -> Option<Span> {
        if span.id()? != self.authored.id() {
            return None;
        }
        let range = span.range()?;
        self.authored.text().get(range.clone())?;
        let offset = self.body_range.as_ref().map_or(0, |r| r.start);
        Some(Span::fake(
            self.generated.id(),
            range.start + offset..range.end + offset,
        ))
    }

    /// Maps a generated span wholly contained in authored text back to the fixture.
    ///
    /// Generated wrapper syntax deliberately has no authored span.
    #[must_use]
    pub fn authored_span(&self, span: Span) -> Option<Span> {
        if span.id()? != self.generated.id() {
            return None;
        }
        let range = span.range()?;
        let offset = self.body_range.as_ref().map_or(0, |r| r.start);
        let start = range.start.checked_sub(offset)?;
        let end = range.end.checked_sub(offset)?;
        self.authored.text().get(start..end)?;
        Some(Span::fake(self.authored.id(), start..end))
    }

    /// Translates an authored parser diagnostic into generated coordinates.
    ///
    /// All labels, traces, fix display spans, and patch byte offsets are moved
    /// together so downstream stages see one internally consistent diagnostic.
    #[must_use]
    pub fn generated_diagnostic(&self, mut diagnostic: SourceDiagnostic) -> SourceDiagnostic {
        let offset = self.body_range.as_ref().map_or(0, |r| r.start);
        let map = |span: Span| self.generated_span(span).unwrap_or(span);
        diagnostic.span = map(diagnostic.span);
        for label in diagnostic.labels.make_mut() {
            label.span = map(label.span);
        }
        for point in diagnostic.trace.make_mut() {
            point.span = map(point.span);
        }
        for fix in diagnostic.fixes.make_mut() {
            fix.span = map(fix.span);
            if let FixDisplay::Inline { span } = &mut fix.display {
                *span = map(*span);
            }
            for patch in fix.patches.make_mut() {
                match patch {
                    Patch::Insert { at, .. } => *at += offset,
                    Patch::Replace { range, .. } | Patch::Delete { range } => {
                        range.start += offset;
                        range.end += offset;
                    }
                }
            }
        }
        diagnostic
    }

    fn diagnostic_span(&self, span: Span) -> Option<Span> {
        self.authored_span(span).or_else(|| {
            let body = self.body_range.as_ref()?;
            let range = span.range()?;
            if range.start <= body.start && range.end >= body.end {
                // Return-contract errors can blame the whole enclosing function.
                Some(Span::fake(
                    self.authored.id(),
                    0..self.authored.text().len(),
                ))
            } else if (body.end..=body.end + 1).contains(&range.start) && range.start == range.end {
                let end = self.authored.text().len();
                Some(Span::fake(self.authored.id(), end..end))
            } else {
                None
            }
        })
    }

    fn authored_fix(&self, fix: &mut Fix) -> bool {
        let Some(id) = fix.span.id() else {
            return true;
        };
        let mut valid = true;
        let patches = fix
            .patches
            .iter()
            .filter_map(|patch| {
                let mapped = self.authored_patch(id, patch);
                valid &= mapped.is_some();
                mapped
            })
            .collect();
        if let Some(span) = self.authored_span(fix.span) {
            fix.span = span;
        } else {
            valid = false;
        }
        if let FixDisplay::Inline { span } = &mut fix.display {
            if let Some(mapped) = self.authored_span(*span) {
                *span = mapped;
            } else {
                valid = false;
            }
        }
        if valid {
            fix.patches = patches;
        } else {
            fix.span = Span::detached();
            fix.patches.clear();
            fix.snippet = None;
        }
        valid
    }

    fn authored_patch(&self, id: FileId, patch: &Patch) -> Option<Patch> {
        let map_range =
            |range: std::ops::Range<usize>| self.authored_span(Span::fake(id, range))?.range();
        match patch {
            Patch::Insert { at, text } => map_range(*at..*at).map(|range| Patch::Insert {
                at: range.start,
                text: text.clone(),
            }),
            Patch::Replace { range, text } => {
                map_range(range.clone()).map(|range| Patch::Replace {
                    range,
                    text: text.clone(),
                })
            }
            Patch::Delete { range } => {
                map_range(range.clone()).map(|range| Patch::Delete { range })
            }
        }
    }

    fn body_offset(&self) -> usize {
        self.body_range.as_ref().map_or(0, |range| range.start)
    }
}

/// Isolated, in-memory implementation of [`World`] for source-based tests.
///
/// The world builds a production [`ModuleGraph`] from overlays beneath a unique
/// project boundary. Its analysis sources may contain a generated body wrapper;
/// use [`TestWorld::authored_world`] when rendering diagnostics to users.
#[derive(Clone, Debug)]
pub struct TestWorld {
    /// Production module graph reachable from the fixture entrypoint.
    pub graph: ModuleGraph,
    /// Library registrations visible during analysis and execution.
    pub library: Library,
    /// Diagnostic policy returned through the [`World`] implementation.
    pub policy: DiagnosticPolicy,
    boundary: PathBuf,
    entry: PathBuf,
    maps: BTreeMap<FileId, SourceMap>,
    markers: BTreeMap<(String, String), Span>,
    output: Arc<Mutex<Vec<u8>>>,
    input: Arc<Mutex<Cursor<Vec<u8>>>>,
    body: bool,
    fragment_errors: Vec<SourceDiagnostic>,
    store: SourceStore,
    marked: bool,
}

/// Builder for an isolated [`TestWorld`].
///
/// Exactly one entrypoint is required. Additional files are always complete
/// module source; only the entrypoint may be a body fixture.
#[derive(Debug, Default)]
pub struct TestWorldBuilder {
    entry: Option<(String, FixtureSource)>,
    files: BTreeMap<String, String>,
    library: Library,
    input: Vec<u8>,
    policy: DiagnosticPolicy,
    marked: bool,
}

struct FixtureFiles {
    store: SourceStore,
    maps: BTreeMap<FileId, SourceMap>,
    markers: BTreeMap<(String, String), Span>,
    fragment_errors: Vec<SourceDiagnostic>,
}

impl FixtureFiles {
    fn add(
        &mut self,
        project: &Project,
        name: &str,
        source: FixtureSource,
        marked: bool,
    ) -> std::io::Result<()> {
        let path = fixture_path(project, name)?;
        let id = self.store.intern(&path);
        if self.maps.contains_key(&id) {
            return Err(std::io::Error::other("duplicate normalized fixture file"));
        }
        let (raw, returns) = match source {
            FixtureSource::Module(text) => (text, None),
            FixtureSource::Body { text, returns } => (text, Some(returns)),
        };
        let (text, ranges) = if marked {
            strip_markers(&raw)?
        } else {
            (raw, BTreeMap::new())
        };
        for (marker, range) in ranges {
            self.markers
                .insert((name.to_owned(), marker), Span::fake(id, range));
        }
        let authored = Source::new(id, text.clone());
        let (generated_text, body_range) = generated_source(id, &text, returns.as_deref())?;
        self.store.set_overlay(&path, generated_text)?;
        let generated = self.store.load(&path)?.source;
        let map = SourceMap {
            authored,
            generated,
            body_range,
        };
        if map.body_range.is_some() {
            self.fragment_errors.extend(
                compose_syntax::parse_body(map.authored.text(), id)
                    .errors()
                    .into_iter()
                    .map(|diagnostic| map.generated_diagnostic(diagnostic.into())),
            );
        }
        self.maps.insert(id, map);
        Ok(())
    }
}

fn fixture_path(project: &Project, name: &str) -> std::io::Result<PathBuf> {
    let relative = Path::new(name);
    if relative.as_os_str().is_empty()
        || relative
            .components()
            .any(|component| !matches!(component, Component::Normal(_)))
    {
        return Err(std::io::Error::other(
            "fixture paths must be relative, without parent components",
        ));
    }
    project.checked_path(&compose_syntax::NoFiles, &project.boundary.join(relative))
}

fn generated_source(
    id: FileId,
    text: &str,
    returns: Option<&str>,
) -> std::io::Result<(String, Option<std::ops::Range<usize>>)> {
    let Some(returns) = returns else {
        return Ok((text.to_owned(), None));
    };
    validate_return_type(id, returns)?;
    let prefix = format!("fn {BODY_FUNCTION}() -> {returns} {{\n");
    let range = prefix.len()..prefix.len() + text.len();
    // The leading newline keeps a trailing line comment from consuming the wrapper.
    Ok((
        format!("{prefix}{text}\n}}\nfn main() {{ {BODY_FUNCTION}(); }}"),
        Some(range),
    ))
}

fn validate_return_type(id: FileId, returns: &str) -> std::io::Result<()> {
    let signature = Source::new(id, format!("fn {BODY_FUNCTION}() -> {returns} {{}}"));
    let functions = signature.module().functions().collect::<Vec<_>>();
    let valid_return = functions
        .first()
        .and_then(|function| function.return_type())
        .is_some_and(|ty| {
            signature
                .span_text(ty.to_untyped().span())
                .is_some_and(|text| text.trim() == returns.trim())
        });
    if signature.root_node().errors().is_empty() && functions.len() == 1 && valid_return {
        Ok(())
    } else {
        Err(std::io::Error::other("invalid fixture return type"))
    }
}

impl TestWorldBuilder {
    /// Defines the fixture entrypoint and its source context.
    ///
    /// # Panics
    ///
    /// Panics if an entrypoint was already configured.
    #[must_use]
    pub fn entrypoint(mut self, path: impl Into<String>, source: impl Into<FixtureSource>) -> Self {
        assert!(self.entry.is_none(), "duplicate fixture entrypoint");
        self.entry = Some((path.into(), source.into()));
        self
    }
    /// Adds an auxiliary module file.
    ///
    /// # Panics
    ///
    /// Panics if the exact path was already added. Normalized path collisions
    /// are reported by [`Self::build`].
    #[must_use]
    pub fn file(mut self, path: impl Into<String>, text: impl Into<String>) -> Self {
        let path = path.into();
        assert!(
            self.files.insert(path, text.into()).is_none(),
            "duplicate fixture file"
        );
        self
    }
    /// Replaces the default language library used by the fixture.
    #[must_use]
    pub fn library(mut self, library: Library) -> Self {
        self.library = library;
        self
    }
    /// Supplies deterministic bytes consumed by [`World::read`].
    #[must_use]
    pub fn input(mut self, input: impl Into<Vec<u8>>) -> Self {
        self.input = input.into();
        self
    }
    /// Enables `[[name:source]]` markers and removes marker syntax from source.
    ///
    /// Marker spans can be retrieved with [`TestWorld::marker`].
    #[must_use]
    pub const fn markers(mut self) -> Self {
        self.marked = true;
        self
    }
    /// Sets the diagnostic policy exposed to production analysis.
    #[must_use]
    pub fn policy(mut self, policy: DiagnosticPolicy) -> Self {
        self.policy = policy;
        self
    }

    /// Builds the isolated project, generated source maps, and module graph.
    ///
    /// Returns an error for missing/duplicate entrypoints, unsafe or colliding
    /// relative paths, malformed markers, invalid body return types, or source
    /// loading failures. Invalid Compose program text remains a successful
    /// fixture build and is reported later as a language diagnostic.
    ///
    /// # Errors
    ///
    /// Returns an I/O error when fixture configuration is invalid or a source
    /// cannot be installed in the in-memory project.
    pub fn build(self) -> std::io::Result<TestWorld> {
        let (entry_name, entry_source) = self
            .entry
            .ok_or_else(|| std::io::Error::other("fixture needs an entrypoint"))?;
        if self.files.contains_key(&entry_name) {
            return Err(std::io::Error::other("duplicate entry file"));
        }
        let boundary = fixture_boundary()?;
        let project = Project {
            boundary: boundary.clone(),
            manifest: None,
        };
        let is_body = matches!(entry_source, FixtureSource::Body { .. });
        let mut sources = FixtureFiles {
            store: fixture_store(),
            maps: BTreeMap::new(),
            markers: BTreeMap::new(),
            fragment_errors: Vec::new(),
        };
        let files = std::iter::once((entry_name.clone(), entry_source)).chain(
            self.files
                .into_iter()
                .map(|(path, text)| (path, module(text))),
        );
        for (name, source) in files {
            sources.add(&project, &name, source, self.marked)?;
        }
        let entry = fixture_path(&project, &entry_name)?;
        let graph = ModuleGraph::build(&project, &mut sources.store, &entry)?;
        Ok(TestWorld {
            graph,
            library: self.library,
            policy: self.policy,
            boundary,
            entry,
            maps: sources.maps,
            markers: sources.markers,
            output: Arc::new(Mutex::new(vec![])),
            input: Arc::new(Mutex::new(Cursor::new(self.input))),
            body: is_body,
            fragment_errors: sources.fragment_errors,
            store: sources.store,
            marked: self.marked,
        })
    }
}

impl TestWorld {
    /// Starts a fixture builder with the default library and diagnostic policy.
    #[must_use]
    pub fn builder() -> TestWorldBuilder {
        TestWorldBuilder::default()
    }
    /// Builds a Unit-returning body fixture at `main.comp`.
    ///
    /// # Panics
    ///
    /// Panics only if the harness cannot construct its fixed valid configuration;
    /// syntax errors in `text` are retained as diagnostics.
    #[must_use]
    pub fn from_body(text: &str) -> Self {
        Self::builder()
            .entrypoint("main.comp", body(text))
            .build()
            .expect("valid fixture")
    }
    /// Creates an empty body fixture.
    #[must_use]
    pub fn new() -> Self {
        Self::from_body("")
    }
    /// Returns whether the entrypoint was supplied as a body fixture.
    #[must_use]
    pub const fn is_body(&self) -> bool {
        self.body
    }
    /// Returns the generated entrypoint consumed by production analysis.
    ///
    /// For a body fixture this includes its function and `main` wrappers.
    #[must_use]
    pub fn entrypoint_src(&self) -> Source {
        self.maps[&self.entry_point()].generated.clone()
    }
    /// Returns authored text for `id`, without any generated wrapper.
    ///
    /// # Errors
    ///
    /// Returns [`FileError::NotFound`] when `id` does not belong to this fixture.
    pub fn authored_source(&self, id: FileId) -> FileResult<Source> {
        self.maps
            .get(&id)
            .map(|m| m.authored.clone())
            .ok_or_else(|| FileError::NotFound(id.path().0.clone()))
    }
    /// Returns the authored/generated provenance map for `id`.
    #[must_use]
    pub fn source_map(&self, id: FileId) -> Option<&SourceMap> {
        self.maps.get(&id)
    }
    /// Returns a named marker span in authored coordinates.
    ///
    /// # Panics
    ///
    /// Panics if markers were not enabled or `(file, name)` does not exist.
    #[must_use]
    pub fn marker(&self, file: &str, name: &str) -> Span {
        self.markers[&(file.to_owned(), name.to_owned())]
    }
    /// Returns all bytes written by the program as UTF-8 text.
    ///
    /// # Panics
    ///
    /// Panics if a runtime writer emitted invalid UTF-8.
    #[must_use]
    pub fn stdout(&self) -> String {
        String::from_utf8(self.output.lock().expect("output lock").clone()).expect("UTF-8 output")
    }
    /// Collects syntax errors for reachable modules in generated coordinates.
    ///
    /// Body fragments are parsed independently before their wrapper is parsed so
    /// an unmatched delimiter cannot be repaired by generated closing syntax.
    #[must_use]
    pub fn syntax_errors(&self) -> Vec<SourceDiagnostic> {
        let mut errors = self.fragment_errors.clone();
        for error in self
            .maps
            .values()
            .filter(|map| {
                self.graph
                    .modules()
                    .any(|(_, module)| module.source.id() == map.generated.id())
            })
            .filter(|map| {
                !self
                    .fragment_errors
                    .iter()
                    .any(|d| d.span.id() == Some(map.generated.id()))
            })
            .flat_map(|map| {
                map.generated
                    .root_node()
                    .errors()
                    .into_iter()
                    .map(SourceDiagnostic::from)
            })
        {
            if !errors
                .iter()
                .any(|d| d.span == error.span && d.message == error.message)
            {
                errors.push(error);
            }
        }
        errors
    }
    /// Collects syntax warnings for every reachable generated module.
    #[must_use]
    pub fn syntax_warnings(&self) -> Vec<SourceDiagnostic> {
        self.maps
            .values()
            .filter(|map| {
                self.graph
                    .modules()
                    .any(|(_, module)| module.source.id() == map.generated.id())
            })
            .flat_map(|map| {
                map.generated
                    .warnings()
                    .into_iter()
                    .map(SourceDiagnostic::from)
            })
            .collect()
    }
    /// Maps a span from generated analysis coordinates to authored coordinates.
    #[must_use]
    pub fn authored_span(&self, span: Span) -> Option<Span> {
        self.source_map(span.id()?)?.authored_span(span)
    }
    /// Maps a span from authored coordinates to generated analysis coordinates.
    #[must_use]
    pub fn generated_span(&self, span: Span) -> Option<Span> {
        self.source_map(span.id()?)?.generated_span(span)
    }
    /// Rewrites a production diagnostic for display against authored source.
    ///
    /// Spans and edits that cross generated wrapper syntax are detached rather
    /// than clamped to unrelated authored text. A note records that provenance.
    pub fn map_diagnostic(&self, mut diagnostic: SourceDiagnostic) -> SourceDiagnostic {
        let map_span = |span: Span| {
            self.source_map(span.id()?)
                .and_then(|m| m.diagnostic_span(span))
        };
        if let Some(span) = map_span(diagnostic.span) {
            diagnostic.span = span;
        } else if diagnostic.span.id().is_some() {
            diagnostic.span = Span::detached();
            diagnostic
                .notes
                .push("diagnostic originates in generated fixture context".into());
        }
        for label in diagnostic.labels.make_mut() {
            if let Some(span) = map_span(label.span) {
                label.span = span;
            } else if label.span.id().is_some() {
                diagnostic
                    .notes
                    .push(format!("generated context: {}", label.message).into());
                label.span = Span::detached();
            }
        }
        for point in diagnostic.trace.make_mut() {
            point.span = map_span(point.span).unwrap_or_else(Span::detached);
        }
        for fix in diagnostic.fixes.make_mut() {
            let Some(id) = fix.span.id() else {
                continue;
            };
            let Some(map) = self.source_map(id) else {
                continue;
            };
            // Edits must fit authored text exactly; never clamp generated edits.
            if !map.authored_fix(fix) {
                diagnostic.notes.push(
                    format!(
                        "fix crosses generated fixture context (offset {})",
                        map.body_offset()
                    )
                    .into(),
                );
            }
        }
        diagnostic
    }
    /// Returns a read-only world view backed by authored rather than generated text.
    ///
    /// Use this view only for diagnostic rendering; production analysis must use
    /// `self` so its spans agree with the generated module graph.
    #[must_use]
    pub const fn authored_world(&self) -> AuthoredWorld<'_> {
        AuthoredWorld(self)
    }

    /// Replace one authored source and rebuild fresh project snapshots.
    /// Machines and analysis reports borrowing this world must be dropped first.
    ///
    /// # Errors
    ///
    /// Returns an I/O error for invalid paths or when the updated overlay or
    /// module graph cannot be rebuilt.
    pub fn edit(&mut self, path: &str, text: &str) -> std::io::Result<()> {
        let project = Project {
            boundary: self.boundary.clone(),
            manifest: None,
        };
        let relative = Path::new(path);
        if relative.as_os_str().is_empty()
            || relative
                .components()
                .any(|c| !matches!(c, Component::Normal(_)))
        {
            return Err(std::io::Error::other("invalid fixture path"));
        }
        let absolute = project.checked_path(self.store.files(), &self.boundary.join(relative))?;
        let id = self.store.intern(&absolute);
        let (text, markers) = if self.marked {
            strip_markers(text)?
        } else {
            (text.to_owned(), BTreeMap::new())
        };
        self.markers.retain(|(file, _), _| file != path);
        for (name, range) in markers {
            self.markers
                .insert((path.to_owned(), name), Span::fake(id, range));
        }
        let old = self.maps.get(&id);
        let (generated, body_range) = if let Some((old, range)) =
            old.and_then(|map| map.body_range.as_ref().map(|range| (map, range)))
        {
            let prefix = &old.generated.text()[..range.start];
            let suffix = &old.generated.text()[range.end..];
            (
                format!("{prefix}{text}{suffix}"),
                Some(prefix.len()..prefix.len() + text.len()),
            )
        } else {
            (text.clone(), None)
        };
        self.store.set_overlay(&absolute, generated)?;
        let map = SourceMap {
            authored: Source::new(id, text),
            generated: self.store.load(&absolute)?.source,
            body_range,
        };
        self.fragment_errors.retain(|d| d.span.id() != Some(id));
        if map.body_range.is_some() {
            self.fragment_errors.extend(
                compose_syntax::parse_body(map.authored.text(), id)
                    .errors()
                    .into_iter()
                    .map(|d| map.generated_diagnostic(d.into())),
            );
        }
        self.maps.insert(id, map);
        self.graph = ModuleGraph::build(&project, &mut self.store, &self.entry)?;
        Ok(())
    }
}

impl Default for TestWorld {
    fn default() -> Self {
        Self::new()
    }
}

impl World for TestWorld {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Tests never run programs, so they observe a fixed clock.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn diagnostic_policy(&self) -> DiagnosticPolicy {
        self.policy.clone()
    }
    fn entry_point(&self) -> FileId {
        self.graph.root().source.id()
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        self.maps
            .get(&id)
            .map(|m| m.generated.clone())
            .ok_or_else(|| FileError::NotFound(id.path().0.clone()))
    }
    fn library(&self) -> &Library {
        &self.library
    }
    fn name(&self, id: FileId) -> String {
        id.path()
            .0
            .strip_prefix(&self.boundary)
            .unwrap_or(&id.path().0)
            .to_string_lossy()
            .replace('\\', "/")
    }
    fn write(
        &self,
        f: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        f(&mut *self.output.lock().expect("output lock"))
    }
    fn read(&self, f: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        f(&mut *self.input.lock().expect("input lock"))
    }
}

/// Diagnostic rendering uses authored text; analysis uses the generated world.
pub struct AuthoredWorld<'a>(&'a TestWorld);
impl World for AuthoredWorld<'_> {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Tests never run programs, so they observe a fixed clock.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn diagnostic_policy(&self) -> DiagnosticPolicy {
        self.0.diagnostic_policy()
    }
    fn entry_point(&self) -> FileId {
        self.0.entry_point()
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        self.0.authored_source(id)
    }
    fn library(&self) -> &Library {
        self.0.library()
    }
    fn name(&self, id: FileId) -> String {
        self.0.name(id)
    }
    fn write(
        &self,
        f: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        self.0.write(f)
    }
    fn read(&self, f: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        self.0.read(f)
    }
}

fn strip_markers(
    input: &str,
) -> std::io::Result<(String, BTreeMap<String, std::ops::Range<usize>>)> {
    // Markers are removed in one left-to-right pass. Recording offsets after
    // appending `before` makes every range refer to the returned, authored text.
    let mut text = String::new();
    let mut remaining = input;
    let mut markers = BTreeMap::new();
    while let Some((before, tail)) = remaining.split_once("[[") {
        text.push_str(before);
        let (marked, after) = tail
            .split_once("]]")
            .ok_or_else(|| std::io::Error::other("unclosed fixture marker"))?;
        let (name, content) = marked
            .split_once(':')
            .ok_or_else(|| std::io::Error::other("marker needs name:source"))?;
        if name.is_empty() || content.contains("[[") {
            return Err(std::io::Error::other("invalid nested marker"));
        }
        let start = text.len();
        text.push_str(content);
        if markers.insert(name.into(), start..text.len()).is_some() {
            return Err(std::io::Error::other("duplicate fixture marker"));
        }
        remaining = after;
    }
    text.push_str(remaining);
    Ok((text, markers))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn documented_module_items_and_local_types_parse() {
        let text = "class Rect {\n    /// Horizontal size.\n    width: Int,\n}\nimpl Rect {\n    /// Returns the horizontal size.\n    pub fn get_width(self) -> Int { self.width }\n} fn main() {\nlet rect = Rect { width: 3 };\nclass Box<T> { value: T }\nlet boxed: Box<Int> = Box { value: 4 };\n} ";
        let world = TestWorld::builder()
            .entrypoint("main.comp", module(text))
            .build()
            .expect("documented module fixture should build");
        assert!(
            world.syntax_errors().is_empty(),
            "{:?}\n{:#?}",
            world.syntax_errors(),
            world.entrypoint_src().root_node()
        );
        assert!(
            world
                .entrypoint_src()
                .module()
                .classes()
                .all(|c| c.try_name().is_some()),
            "{:#?}",
            world.entrypoint_src().root_node()
        );
    }
    #[test]
    fn module_and_body_are_distinct_and_malformed_bodies_cannot_escape() {
        let module = TestWorld::builder()
            .entrypoint("main.comp", module("let n = 1;"))
            .build()
            .expect("module fixture should build");
        assert!(!module.syntax_errors().is_empty());
        assert!(
            TestWorld::from_body("let n = 1;")
                .syntax_errors()
                .is_empty()
        );
        for text in ["{ let n = 1;", "} fn escaped() {}", "let n = ("] {
            let world = TestWorld::from_body(text);
            assert!(!world.syntax_errors().is_empty(), "{text}");
            assert!(
                world
                    .syntax_errors()
                    .iter()
                    .all(|d| world.authored_span(d.span).is_some())
            );
        }
        assert!(
            TestWorld::from_body("// final comment")
                .syntax_errors()
                .is_empty()
        );
    }

    #[test]
    fn unicode_markers_eof_fixes_and_placeholders_round_trip() {
        use compose_syntax::{FixBuilder, Label, Snippet};
        let world = TestWorld::builder()
            .entrypoint(
                "main.comp",
                body("// 😀\r\nlet [[binding:café]] = 1;\r\n[[eof:]]"),
            )
            .markers()
            .build()
            .expect("marked Unicode fixture should build");
        let marker = world.marker("main.comp", "binding");
        let file = marker.id().expect("fixture marker should have a file ID");
        let generated = world
            .generated_span(marker)
            .expect("authored marker should map to generated source");
        assert_eq!(world.authored_span(generated), Some(marker));
        let eof = world.marker("main.comp", "eof");
        assert_eq!(
            world.authored_span(
                world
                    .generated_span(eof)
                    .expect("authored EOF marker should map to generated source"),
            ),
            Some(eof)
        );
        assert!(
            world.generated_span(Span::fake(file, 4..5)).is_none(),
            "split UTF-8 is invalid"
        );
        let mut snippet = Snippet::default();
        snippet.push_text(": ");
        snippet.push_placeholder(compose_utils::id::IdAllocator::new().allocate(), "Int");
        let mut builder = FixBuilder::new("annotate", marker);
        builder
            .insert_snippet_after(&marker, snippet)
            .expect("valid marker should accept a trailing snippet");
        let mut diagnostic = SourceDiagnostic::error(marker, "example");
        diagnostic.labels.push(Label::secondary(eof, "end"));
        diagnostic.fixes.push(builder.build());
        let mapped = world.map_diagnostic(
            world
                .source_map(file)
                .expect("fixture marker source should have a source map")
                .generated_diagnostic(diagnostic.clone()),
        );
        assert_eq!(mapped, diagnostic);
        let mut generated = world
            .source_map(file)
            .expect("fixture marker source should have a source map")
            .generated_diagnostic(diagnostic);
        generated.fixes.make_mut()[0].patches.push(Patch::Insert {
            at: 0,
            text: "bad".into(),
        });
        let mapped = world.map_diagnostic(generated);
        assert!(mapped.fixes[0].patches.is_empty());
        assert!(mapped.fixes[0].snippet.is_none());
        assert!(!mapped.notes.is_empty());
    }

    #[test]
    fn overlays_follow_production_modules_and_rebuild_after_missing_files_appear() {
        let mut world = TestWorld::builder()
            .entrypoint(
                "src/main.comp",
                module("mod child; fn main() { child::value(); }"),
            )
            .build()
            .expect("module fixture should build before the child exists");
        let entry_id = world.entry_point();
        let revision = world.graph.source_revision;
        assert!(!world.graph.diagnostics.is_empty());
        world
            .edit("src/child.cmps", "pub fn value() -> Int { 1 }")
            .expect("adding the referenced child should rebuild the fixture");
        assert!(
            world.graph.diagnostics.is_empty(),
            "{:?}",
            world.graph.diagnostics
        );
        assert_eq!(world.graph.len(), 2);
        assert_eq!(world.entry_point(), entry_id);
        assert!(world.graph.source_revision > revision);
        assert!(
            !world.boundary.exists(),
            "overlay fixtures need no physical directory"
        );
        let other = TestWorld::from_body("");
        assert_ne!(other.entry_point(), world.entry_point());
    }

    #[test]
    fn invalid_paths_markers_and_return_contracts_are_rejected() {
        for path in ["", "../outside.comp", "C:/outside.comp"] {
            assert!(
                TestWorld::builder()
                    .entrypoint(path, body(""))
                    .build()
                    .is_err()
            );
        }
        for ty in ["", "Int {} fn injected()", "Int { 1 }"] {
            assert!(
                TestWorld::builder()
                    .entrypoint("main.comp", body("").returns(ty))
                    .build()
                    .is_err(),
                "{ty}"
            );
        }
        for text in ["[[a:x]] [[a:y]]", "[[a:x", "[[a:[[b:x]]]]"] {
            assert!(
                TestWorld::builder()
                    .entrypoint("main.comp", body(text))
                    .markers()
                    .build()
                    .is_err()
            );
        }
        assert!(
            TestWorld::from_body("let xs = [[1], [2]];")
                .syntax_errors()
                .is_empty()
        );
    }

    #[test]
    fn unreferenced_files_do_not_change_the_production_analysis_scope() {
        let world = TestWorld::builder()
            .entrypoint("main.cmps", module("fn main() {}"))
            .file("unreferenced.cmps", "let broken = (")
            .build()
            .expect("unreferenced malformed source should not prevent fixture construction");
        assert!(world.syntax_errors().is_empty());
        assert_eq!(world.graph.len(), 1);
    }
}
