//! Translation between compiler analysis and LSP diagnostics, navigation, and edits.

use crate::positions;
use compose_library::diag::{FileError, FileResult, Severity};
use compose_library::{Library, SourceDiagnostic, World};
use compose_resolve::{
    ExprId, SymbolId,
    symbol::{SymbolKind, SymbolOrigin},
};
use compose_syntax::{FileId, Fix, Lexer, Patch, PatchEngine, Source, Span, SyntaxKind};
use compose_types::{DeclaredType, FileCheckResult};
use lsp_types::{
    CodeAction, CodeActionKind, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity,
    DocumentChanges, Hover, HoverContents, LanguageString, Location, MarkedString, MarkupContent,
    MarkupKind, NumberOrString, OneOf, OptionalVersionedTextDocumentIdentifier, Position,
    PrepareRenameResponse, Range, TextDocumentEdit, TextEdit, Uri, WorkspaceEdit,
};
use std::io::{Read, Write};

/// Read-only compiler world for one open document and its linked modules.
struct EditorWorld<'a> {
    /// Root source analyzed for this document view.
    source: Source,
    /// Shared language definitions.
    library: &'a Library,
    /// Other sources reachable from the root project graph.
    modules: Vec<Source>,
}

/// Symbol-name adapter that renders an interface's own parameter as `Self`.
struct HoverNames<'a> {
    /// Resolved declarations used for ordinary generic names.
    symbols: &'a compose_resolve::symbol::SymbolTable,
    /// Interface self parameter, when formatting an interface member.
    self_parameter: Option<compose_typeinfo::TypeParameterId>,
}

impl compose_typeinfo::SymbolNames for HoverNames<'_> {
    fn symbol_name(&self, id: compose_typeinfo::TypeParameterId) -> Option<&str> {
        if Some(id) == self.self_parameter {
            Some("Self")
        } else {
            self.symbols
                .get(id)
                .map(|symbol| symbol.metadata().name.as_str())
        }
    }

    fn associated_type_name(&self, id: compose_typeinfo::AssociatedTypeId) -> Option<&str> {
        self.symbols
            .get(id)
            .map(|symbol| symbol.metadata().name.as_str())
    }
}

/// Fully resolved hover payload before conversion to LSP markup.
struct HoverTarget {
    /// Source token covered by the hover.
    span: Span,
    /// Compose declaration or type summary.
    value: String,
    /// Optional authored or implementation documentation.
    documentation: Option<String>,
}

/// Collects generic bounds from functions enclosing the cursor.
fn enclosing_bounds(
    node: &compose_syntax::SyntaxNode,
    cursor: usize,
    report: &FileCheckResult,
    bounds: &mut Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)>,
) {
    use compose_syntax::ast::{AstNode, FnItem};

    if !node
        .span()
        .range()
        .is_some_and(|range| range.start <= cursor && cursor <= range.end)
    {
        return;
    }
    if let Some(item) = node.cast::<FnItem<'_>>()
        && let Some(signature) = item
            .try_name()
            .and_then(|name| report.source().expression_ids().get_expr_id(name.span()))
            .and_then(|expr| report.source().resolution().expr_to_symbol().get(&expr))
            .and_then(|symbol| {
                report
                    .source()
                    .resolution()
                    .symbol_table()
                    .function_id(*symbol)
            })
            .and_then(|id| report.function(id))
            .map(|function| function.signature)
    {
        bounds.extend(signature.bounds.clone());
    }
    for child in node.children() {
        enclosing_bounds(child, cursor, report, bounds);
    }
}

impl World for EditorWorld<'_> {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Editor analysis checks documents and never runs them, so it observes a fixed
    /// clock instead of asking the host for one.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn entry_point(&self) -> FileId {
        self.source.id()
    }

    /// Unsaved editor buffers are named by their `untitled:` URI; reports show
    /// only the name the user gave the buffer.
    fn name(&self, id: FileId) -> String {
        let name = id.path().as_path().display().to_string();
        match name.strip_prefix("untitled:") {
            Some(rest) => rest.to_owned(),
            None => name,
        }
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        if id == self.source.id() {
            Ok(self.source.clone())
        } else if let Some(source) = self.modules.iter().find(|source| source.id() == id) {
            Ok(source.clone())
        } else {
            Err(FileError::NotFound(id.path().as_path().clone()))
        }
    }
    fn library(&self) -> &Library {
        self.library
    }
    fn write(
        &self,
        _: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Err(std::io::Error::other(
            "editor analysis cannot execute program I/O",
        ))
    }
    fn read(&self, _: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        Err(std::io::Error::other(
            "editor analysis cannot execute program I/O",
        ))
    }
}

/// The `compose/diagnosticReport` result: a document's diagnostics as the CLI renders them.
#[derive(Debug, serde::Serialize)]
pub(crate) struct Report {
    /// The document's name as the rendered locations spell it.
    pub name: String,
    /// One rendered report per diagnostic, in CLI order.
    pub diagnostics: Vec<ReportedDiagnostic>,
}

/// One diagnostic rendered as role-tagged terminal text.
#[derive(Debug, serde::Serialize)]
pub(crate) struct ReportedDiagnostic {
    /// LSP severity of the diagnostic.
    pub severity: DiagnosticSeverity,
    /// Primary span in this document, absent when it lies elsewhere.
    pub range: Option<Range>,
    /// The rendered text as `[role, text]` pairs.
    pub segments: Vec<crate::report::Segment>,
}

/// Checked editor document together with its protocol identity and project view.
pub(crate) struct Document {
    /// Opaque client identity for the open document.
    pub uri: Uri,
    /// Latest accepted client version.
    pub version: i32,
    /// Current unsaved text.
    pub text: String,
    /// Compiler source corresponding to `text`.
    source: Source,
    /// Static analysis report when checking succeeded.
    report: Option<FileCheckResult>,
    /// Source diagnostics retained for publishing and code actions.
    diagnostics: Vec<SourceDiagnostic>,
    /// Sources reachable from a linked project root.
    module_sources: Vec<Source>,
    /// Linked graph used for module navigation and resource renames.
    module_graph: Option<compose_project::ModuleGraph>,
}

impl Document {
    /// Classifies every token of the current text for editor coloring.
    pub(crate) fn semantic_tokens(&self) -> lsp_types::SemanticTokens {
        let highlights = compose_syntax::highlight(self.source.root_node());
        crate::tokens::encode(&self.text, &highlights)
    }

    /// Completes receiver members visible at the requested position.
    pub(crate) fn completion(&self, position: Position) -> Vec<lsp_types::CompletionItem> {
        let Some(report) = &self.report else {
            return vec![];
        };
        let Some(cursor) = positions::offset(&self.text, position) else {
            return vec![];
        };
        let prefix = &self.text[..cursor];
        let Some(dot) = prefix.rfind('.') else {
            return vec![];
        };
        let member_prefix = &prefix[dot + 1..];
        if !member_prefix
            .chars()
            .all(|ch| ch.is_alphanumeric() || ch == '_')
        {
            return vec![];
        }
        let receiver = report
            .expressions()
            .bodies()
            .values()
            .flat_map(compose_types::TypingResult::expression_types)
            .filter_map(|(expr, ty)| {
                let span = report.source().expression_ids().get_span(*expr)?;
                let range = span.range()?;
                (span.id() == Some(self.source.id()) && range.end == dot).then_some((
                    range.len(),
                    ty,
                    span,
                ))
            })
            .min_by_key(|(len, _, _)| *len)
            .map(|(_, ty, span)| (ty, span));
        let Some((receiver, receiver_span)) = receiver else {
            return vec![];
        };
        let mut bounds = Vec::new();
        enclosing_bounds(self.source.root_node(), cursor, report, &mut bounds);
        let mut items = std::collections::BTreeMap::new();
        for member in report.receiver_members(receiver, &bounds, receiver_span) {
            if !member.name.starts_with(member_prefix) {
                continue;
            }
            let concrete_method = report.is_concrete_member(member);
            let documentation = report
                .function(member.symbol)
                .and_then(|function| function.symbol.metadata().documentation.as_ref())
                .map(|docs| lsp_types::Documentation::String(docs.to_string()));
            items
                .entry(member.name.clone())
                .or_insert_with(|| lsp_types::CompletionItem {
                    label: member.name.clone(),
                    kind: Some(lsp_types::CompletionItemKind::METHOD),
                    detail: Some(if concrete_method { "concrete fn" } else { "fn" }.into()),
                    documentation,
                    ..lsp_types::CompletionItem::default()
                });
        }
        items.into_values().collect()
    }
    /// Checks an isolated document identified only by its URI.
    ///
    /// `id` names the document for diagnostics and must stay live while the
    /// document is in use.
    pub(crate) fn new(
        id: FileId,
        uri: Uri,
        version: i32,
        text: String,
        library: &Library,
    ) -> FileResult<Self> {
        // URIs are opaque identities. This also supports unsaved/untitled documents,
        // avoids platform-specific URI-to-path conversion, and never reads disk.
        let source = Source::new(id, text.clone());
        let world = EditorWorld {
            source: source.clone(),
            library,
            modules: Vec::new(),
        };
        let report = compose_types::check_file(&world)?;
        let mut diagnostics = report.source_diagnostics();
        diagnostics.extend(report.messages().warnings().iter().cloned());
        Ok(Self {
            uri,
            version,
            text,
            source,
            report: Some(report),
            diagnostics,
            module_sources: Vec::new(),
            module_graph: None,
        })
    }

    /// Checks a document through the complete project graph that contains it.
    pub(crate) fn linked(
        uri: Uri,
        version: i32,
        source: Source,
        graph: &compose_project::ModuleGraph,
        library: &Library,
    ) -> FileResult<Self> {
        let world = EditorWorld {
            source: graph.root().source.clone(),
            library,
            modules: graph
                .modules()
                .map(|(_, module)| module)
                .map(|module| module.source.clone())
                .collect(),
        };
        let report = compose_types::check_program(&world, graph)?;
        let mut diagnostics = report.source_diagnostics();
        diagnostics.extend(report.messages().warnings().iter().cloned());
        Ok(Self {
            uri,
            version,
            text: source.text().to_owned(),
            source,
            report: Some(report),
            diagnostics,
            module_sources: world.modules,
            module_graph: Some(graph.clone()),
        })
    }

    /// Converts a compiler span into a source-aware LSP location.
    fn location(&self, span: Span) -> Option<Location> {
        if span.id()? == self.source.id() {
            return Some(Location::new(self.uri.clone(), self.span_range(span)?));
        }
        let source = self
            .module_sources
            .iter()
            .find(|source| Some(source.id()) == span.id())?;
        Some(Location::new(
            crate::workspace::file_uri(source.id().path().as_path())?,
            positions::range(source.text(), span.range()?)?,
        ))
    }

    /// Converts a span in the current document into an LSP range.
    fn span_range(&self, span: Span) -> Option<Range> {
        if span.id()? != self.source.id() {
            return None;
        }
        positions::range(&self.text, span.range()?)
    }

    /// Converts one compiler diagnostic into its LSP representation.
    fn diagnostic(&self, diagnostic: &SourceDiagnostic, related: bool) -> Option<Diagnostic> {
        let mut message = diagnostic.message.to_string();
        for note in diagnostic
            .label_message
            .iter()
            .chain(diagnostic.notes.iter())
        {
            message.push('\n');
            message.push_str(note);
        }
        for hint in &diagnostic.hints {
            message.push_str("\nHelp: ");
            message.push_str(hint);
        }
        let related_information: Vec<_> = diagnostic
            .labels
            .iter()
            .filter_map(|label| {
                Some(DiagnosticRelatedInformation {
                    location: self.location(label.span)?,
                    message: label.message.to_string(),
                })
            })
            .collect();
        if !related {
            for label in &related_information {
                message.push('\n');
                message.push_str(&label.message);
            }
        }
        Some(Diagnostic {
            range: self.span_range(diagnostic.span)?,
            severity: Some(match diagnostic.severity {
                Severity::Error => DiagnosticSeverity::ERROR,
                Severity::Warning => DiagnosticSeverity::WARNING,
                Severity::Note => DiagnosticSeverity::INFORMATION,
            }),
            code: diagnostic
                .code
                .map(|code| NumberOrString::String(code.code.to_string())),
            source: Some("compose".into()),
            message,
            related_information: (related && !related_information.is_empty())
                .then_some(related_information),
            ..Diagnostic::default()
        })
    }

    /// Renders every diagnostic as `compose check` prints it, warnings first, each
    /// with the range of its primary span when that span is in this document.
    pub(crate) fn report(&self, library: &Library) -> Report {
        let world = EditorWorld {
            source: self.source.clone(),
            library,
            modules: self.module_sources.clone(),
        };
        let config = crate::report::config();
        let (warnings, others): (Vec<_>, Vec<_>) = self
            .diagnostics
            .iter()
            .partition(|diagnostic| diagnostic.severity == Severity::Warning);
        let diagnostics = warnings
            .into_iter()
            .chain(others)
            .map(|diagnostic| {
                let mut writer = crate::report::Segments::default();
                // Writing to memory cannot fail; a missing source drops only its snippet.
                let _ = compose_library::diag::write_diagnostics(
                    &world,
                    std::slice::from_ref(diagnostic),
                    &[],
                    &mut writer,
                    &config,
                );
                ReportedDiagnostic {
                    severity: match diagnostic.severity {
                        Severity::Error => DiagnosticSeverity::ERROR,
                        Severity::Warning => DiagnosticSeverity::WARNING,
                        Severity::Note => DiagnosticSeverity::INFORMATION,
                    },
                    range: self.span_range(diagnostic.span),
                    segments: writer.finish(),
                }
            })
            .collect();
        Report {
            name: World::name(&world, self.source.id()),
            diagnostics,
        }
    }

    /// Returns all diagnostics ready for publication.
    pub(crate) fn diagnostics(&self, related: bool) -> Vec<Diagnostic> {
        self.diagnostics
            .iter()
            .filter_map(|d| self.diagnostic(d, related))
            .collect()
    }

    /// Finds the narrowest resolved symbol occurrence at a position.
    fn symbol_at(&self, position: Position) -> Option<(ExprId, SymbolId)> {
        let offset = positions::offset(&self.text, position)?;
        let report = self.report.as_ref()?;
        report
            .source()
            .resolution()
            .expr_to_symbol()
            .iter()
            .chain(report.expressions().members().iter())
            .filter_map(|(expr, symbol)| {
                let span = report.source().expression_ids().get_span(*expr)?;
                if span.id()? != self.source.id() {
                    return None;
                }
                let range = span.range()?;
                // Prefer a containing token; permit the cursor just after a name.
                (range.start <= offset && offset <= range.end).then_some((
                    (usize::from(offset == range.end), range.len()),
                    (*expr, *symbol),
                ))
            })
            .min_by_key(|(rank, _)| *rank)
            .map(|(_, symbol)| symbol)
    }

    /// Finds the declaration location of a resolved symbol.
    fn definition_of(&self, symbol: SymbolId) -> Option<Location> {
        let report = self.report.as_ref()?;
        let symbol = report.source().resolution().symbol_table().get(symbol)?;
        if let Some((file, range)) = &symbol.definition_location {
            let source = if *file == self.source.id() {
                &self.source
            } else {
                self.module_sources
                    .iter()
                    .find(|source| source.id() == *file)?
            };
            let uri = if *file == self.source.id() {
                self.uri.clone()
            } else {
                crate::workspace::file_uri(file.path().as_path())?
            };
            return Some(Location::new(
                uri,
                positions::range(source.text(), range.clone())?,
            ));
        }
        let origin = symbol.symbol_origin.expr_id()?;
        self.location(report.source().expression_ids().get_span(origin)?)
    }

    /// Resolves go-to-definition at the requested position.
    pub(crate) fn definition(&self, position: Position) -> Option<Location> {
        self.definition_of(self.symbol_at(position)?.1)
    }

    /// Captures are synthetic bindings of the same source name. Explicit import
    /// aliases, in contrast, have their own spelling and must remain independent.
    /// Normalizes aliases and capture identities for coordinated rename.
    fn rename_identity(&self, mut id: SymbolId) -> Option<SymbolId> {
        let symbols = self.report.as_ref()?.source().resolution().symbol_table();
        for _ in 0..=symbols.iter().count() {
            match symbols.get(id)?.symbol_origin {
                SymbolOrigin::Capture { source, .. } => id = source,
                _ => return Some(id),
            }
        }
        None
    }

    /// Returns the authored source that owns a compiler span.
    fn source_for(&self, span: Span) -> Option<&Source> {
        let id = span.id()?;
        if id == self.source.id() {
            Some(&self.source)
        } else {
            self.module_sources.iter().find(|source| source.id() == id)
        }
    }

    /// Locates a declaration name within a broader declaration span.
    fn name_location(&self, span: Span, name: &str) -> Option<Location> {
        let source = self.source_for(span)?;
        // Some expression mappings cover an entire access or call. Only edit
        // precise name spans, never the enclosing expression.
        (source.span_text(span)? == name && self.valid_identifier(name))
            .then(|| self.location(span))?
    }

    /// Checks whether text is an available Compose identifier spelling.
    pub(crate) fn valid_identifier(&self, name: &str) -> bool {
        if matches!(name, "self" | "Self" | "super" | "crate") {
            return false;
        }
        let mut lexer = Lexer::new(name, self.source.id());
        let (kind, node) = lexer.next();
        kind == SyntaxKind::Ident && node.span().range() == Some(0..name.len())
    }

    /// Resolves a position to the canonical rename identity and declaration.
    fn rename_target(&self, position: Position) -> Option<(SymbolId, Location, String)> {
        let report = self.report.as_ref()?;
        let (expr, symbol) = self.symbol_at(position)?;
        let symbol = self.rename_identity(symbol)?;
        let binding = report.source().resolution().symbol_table().get(symbol)?;
        let origin = binding.symbol_origin.expr_id()?;
        let origin_span = report.source().expression_ids().get_span(origin)?;
        self.name_location(origin_span, &binding.name)?;
        let location = self.name_location(
            report.source().expression_ids().get_span(expr)?,
            &binding.name,
        )?;
        // A source implementation of a builtin contract cannot rename that
        // contract. Every member in a rename family must have a source name.
        for member in self.rename_family(symbol) {
            let member = report.source().resolution().symbol_table().get(member)?;
            self.name_location(
                report
                    .source()
                    .expression_ids()
                    .get_span(member.symbol_origin.expr_id()?)?,
                &member.name,
            )?;
        }
        Some((symbol, location, binding.name.to_string()))
    }

    /// Collects declarations that must be renamed as one semantic family.
    fn rename_family(&self, symbol: SymbolId) -> Vec<SymbolId> {
        let Some(report) = &self.report else {
            return vec![symbol];
        };
        let contract = report
            .declarations()
            .implementation_members()
            .iter()
            .find(|(_, member)| member.symbol() == symbol)
            .and_then(|((index, name), _)| {
                let DeclaredType::App(interface, _) = &report
                    .declarations()
                    .implementations()
                    .get(index.index())?
                    .interface
                else {
                    return None;
                };
                report.declarations().declared_members().iter().find(|member| member.name == *name
                    && matches!(&member.owner, DeclaredType::App(owner, _) if owner == interface))
            })
            .or_else(|| {
                report
                    .declarations()
                    .declared_members()
                    .iter()
                    .find(|member| member.symbol.symbol() == symbol)
            });
        let Some(contract) = contract else {
            return vec![symbol];
        };
        let DeclaredType::App(owner, _) = &contract.owner else {
            return vec![symbol];
        };
        let mut family = vec![contract.symbol.symbol()];
        family.extend(
            report
                .declarations().implementation_members()
                .iter()
                .filter_map(|((index, name), member)| {
                    (name == &contract.name
                        && matches!(&report.declarations().implementations().get(index.index())?.interface,
                DeclaredType::App(interface, _) if interface == owner))
                    .then_some(member.symbol())
                }),
        );
        family
    }

    /// Returns the declaration range and placeholder accepted by prepare-rename.
    pub(crate) fn prepare_rename(&self, position: Position) -> Option<PrepareRenameResponse> {
        let (_, location, placeholder) = self.rename_target(position)?;
        Some(PrepareRenameResponse::RangeWithPlaceholder {
            range: location.range,
            placeholder,
        })
    }

    /// Collects and orders every source location participating in a rename.
    pub(crate) fn rename_locations(&self, position: Position) -> Option<Vec<Location>> {
        let (symbol, _, name) = self.rename_target(position)?;
        let family = self.rename_family(symbol);
        let report = self.report.as_ref()?;
        let mut locations: Vec<_> = report
            .source()
            .resolution()
            .expr_to_symbol()
            .iter()
            .chain(report.expressions().members().iter())
            .map(|(expr, id)| (*expr, *id))
            .chain(
                report
                    .source()
                    .resolution()
                    .usages()
                    .iter()
                    .map(|usage| (usage.expr_id, usage.symbol_id)),
            )
            .filter(|(_, id)| {
                self.rename_identity(*id)
                    .is_some_and(|id| family.contains(&id))
            })
            .filter_map(|(expr, _)| {
                self.name_location(report.source().expression_ids().get_span(expr)?, &name)
            })
            .collect();
        for member in family {
            let origin = report
                .source()
                .resolution()
                .symbol_table()
                .get(member)?
                .symbol_origin
                .expr_id()?;
            locations.push(
                self.name_location(report.source().expression_ids().get_span(origin)?, &name)?,
            );
        }
        locations.sort_by_key(|location| {
            (
                location.uri.as_str().to_owned(),
                location.range.start,
                location.range.end,
            )
        });
        locations.dedup();
        Some(locations)
    }

    /// Reports whether a rename target denotes a class field.
    pub(crate) fn rename_is_field(&self, position: Position) -> bool {
        self.rename_target(position)
            .and_then(|(symbol, _, _)| {
                self.report
                    .as_ref()?
                    .source()
                    .resolution()
                    .symbol_table()
                    .get(symbol)
            })
            .is_some_and(|symbol| symbol.symbol_kind == SymbolKind::Field)
    }

    /// Only graph-owned modules can request resource moves. Aliases and inline
    /// declarations keep their own binding identities.
    /// Computes filesystem resource moves required by an external module rename.
    pub(crate) fn module_renames(
        &self,
        files: &dyn compose_syntax::Vfs,
        position: Position,
        new_name: &str,
    ) -> Result<Vec<(Uri, Uri)>, String> {
        let Some((symbol, _, old_name)) = self.rename_target(position) else {
            return Ok(vec![]);
        };
        let Some(graph) = &self.module_graph else {
            return Ok(vec![]);
        };
        let Some(program) = self
            .report
            .as_ref()
            .map(|report| report.source().resolution().program())
        else {
            return Ok(vec![]);
        };
        let Some(declaration) = program.declaration_for_symbol(symbol) else {
            return Ok(vec![]);
        };
        let compose_resolve::program::DeclarationKind::Module(module) =
            program.index().declaration(declaration).kind
        else {
            return Ok(vec![]);
        };
        if old_name == new_name {
            return Ok(vec![]);
        }
        let module_id = module;
        let module = &graph[module_id];
        let Some(parent) = module.parent else {
            return Ok(vec![]);
        };
        let external = module.source.id() != graph[parent].source.id();
        // Inline modules with external descendants also own their descendants'
        // lookup directory; it must follow the inline name to preserve loading.
        let directory = &module.directory;
        let has_descendants = graph.modules().any(|(_, child)| {
            let Some(parent) = child.parent else {
                return false;
            };
            if child.source.id() == graph[parent].source.id() {
                return false;
            }
            let mut ancestor = Some(parent);
            while let Some(id) = ancestor {
                if id == module_id {
                    return true;
                }
                ancestor = graph[id].parent;
            }
            false
        });
        if !external && !has_descendants {
            return Ok(vec![]);
        }
        let new_directory = directory.with_file_name(new_name);
        let mut moves = Vec::new();
        let flat = external && files.is_file(&directory.with_extension("cmps"));
        if flat {
            moves.push((
                directory.with_extension("cmps"),
                new_directory.with_extension("cmps"),
            ));
        }
        if (!flat && external) || has_descendants {
            moves.push((directory.clone(), new_directory.clone()));
        }
        // Check both loading alternatives, including an existing directory even
        // when the module currently uses the flat-file layout. Never overwrite.
        for destination in [new_directory.with_extension("cmps"), new_directory] {
            if files
                .kind(&destination)
                .map_err(|error| error.to_string())?
                .is_some()
            {
                // A case-only rename can resolve to the same existing resource
                // on case-insensitive filesystems. It is not an overwrite.
                let identity = files
                    .canonical(&destination)
                    .map_err(|error| error.to_string())?;
                if moves.iter().any(|(old, _)| {
                    cfg!(windows)
                        && old.to_string_lossy().to_lowercase()
                            == destination.to_string_lossy().to_lowercase()
                        && files.canonical(old).ok().as_ref() == Some(&identity)
                }) {
                    continue;
                }
                return Err(format!(
                    "module rename destination already exists: {}",
                    destination.display()
                ));
            }
        }
        moves
            .into_iter()
            .map(|(old, new)| {
                Ok((
                    crate::workspace::file_uri(&old).ok_or("invalid module source URI")?,
                    crate::workspace::file_uri(&new).ok_or("invalid module destination URI")?,
                ))
            })
            .collect()
    }

    /// Builds one rename edit, expanding shorthand syntax when necessary.
    pub(crate) fn rename_edit(&self, location: &Location, new_name: &str, field: bool) -> TextEdit {
        use compose_syntax::ast::{AstNode, ClassLiteralField};

        /// Reports whether a byte range is the shared key/value token of shorthand syntax.
        fn shorthand(node: &compose_syntax::SyntaxNode, bytes: &std::ops::Range<usize>) -> bool {
            let spans = node
                .cast::<ClassLiteralField<'_>>()
                .map(|field| (field.name().span(), field.value().span()));
            spans.is_some_and(|(key, value)| key == value && value.range().as_ref() == Some(bytes))
                || node.children().any(|child| shorthand(child, bytes))
        }

        let source = if location.uri == self.uri {
            Some(&self.source)
        } else {
            self.module_sources.iter().find(|source| {
                crate::workspace::file_uri(source.id().path().as_path()).as_ref()
                    == Some(&location.uri)
            })
        };
        let replacement = source
            .and_then(|source| {
                let start = positions::offset(source.text(), location.range.start)?;
                let end = positions::offset(source.text(), location.range.end)?;
                shorthand(source.root_node(), &(start..end)).then(|| {
                    if field {
                        format!("{new_name}: {}", &source.text()[start..end])
                    } else {
                        format!("{}: {new_name}", &source.text()[start..end])
                    }
                })
            })
            .unwrap_or_else(|| new_name.to_owned());
        TextEdit::new(location.range, replacement)
    }

    /// Builds hover information for the symbol or literal at a position.
    pub(crate) fn hover(&self, position: Position) -> Option<Hover> {
        let report = self.report.as_ref()?;
        let target = if let Some((expr, symbol)) = self.symbol_at(position) {
            Self::symbol_hover(report, expr, symbol)?
        } else {
            self.literal_hover(report, position)?
        };
        let contents = Self::hover_contents(report, &target);
        Some(Hover {
            contents,
            range: Some(self.span_range(target.span)?),
        })
    }

    /// Builds hover data for a resolved symbol occurrence.
    fn symbol_hover(
        report: &FileCheckResult,
        expr: ExprId,
        symbol_id: SymbolId,
    ) -> Option<HoverTarget> {
        let symbols = report.source().resolution().symbol_table();
        let symbol = symbols.get(symbol_id)?;
        let canonical = symbols.canonical(symbol_id);
        let value = Self::symbol_hover_value(report, expr, symbol_id, canonical)?;
        let span = report.source().expression_ids().get_span(expr)?;
        let mut documentation = symbol.documentation.as_deref().map(str::to_owned);
        if let Some(implementation) = Self::implementation_documentation(report, canonical, span) {
            documentation = Some(format!(
                "{}{}Implementation:\n\n{implementation}",
                documentation.as_deref().unwrap_or(""),
                if documentation.is_some() { "\n\n" } else { "" }
            ));
        }
        Some(HoverTarget {
            span,
            value,
            documentation,
        })
    }

    /// Formats the declaration or inferred type represented by a symbol.
    fn symbol_hover_value(
        report: &FileCheckResult,
        expr: ExprId,
        symbol_id: SymbolId,
        canonical: SymbolId,
    ) -> Option<String> {
        let symbols = report.source().resolution().symbol_table();
        let symbol = symbols.get(symbol_id)?;
        if let Some(signature) = symbols
            .function_id(canonical)
            .and_then(|id| report.function(id))
            .map(|function| function.signature)
        {
            return Some(Self::format_signature_hover(
                report,
                symbol.name.as_str(),
                signature,
            ));
        }
        if let Some(ty) = report.expressions().bodies().values().find_map(|body| {
            body.expression_types()
                .get(&expr)
                .or_else(|| body.binding_types().get(&symbol_id))
        }) {
            return Some(format!(
                "{}: {}",
                symbol.name,
                ty.display_with_symbols(Some(symbols))
            ));
        }
        if let Some(ty) = symbols
            .field_id(symbol_id)
            .and_then(|id| report.field(id))
            .map(|field| field.ty)
        {
            return Some(format!(
                "{}: {}",
                symbol.name,
                ty.display_with_symbols(Some(symbols))
            ));
        }
        (symbol.symbol_kind == SymbolKind::Type).then(|| format!("type {}", symbol.name))
    }

    /// Formats a callable signature, including generic and evidence bounds.
    fn format_signature_hover(
        report: &FileCheckResult,
        name: &str,
        signature: &compose_typeinfo::FunctionSignature<DeclaredType>,
    ) -> String {
        let symbols = report.source().resolution().symbol_table();
        let own_self = signature
            .bounds
            .iter()
            .find_map(|(subject, interface, mode)| match (subject, interface) {
                (DeclaredType::Param(parameter), DeclaredType::App(identity, _))
                    if report.declarations().interface_self().get(identity) == Some(parameter) =>
                {
                    Some((*parameter, *mode))
                }
                _ => None,
            });
        let names = HoverNames {
            symbols,
            self_parameter: own_self.map(|(parameter, _)| parameter),
        };
        let generics: Vec<_> = signature
            .type_parameters
            .iter()
            .filter(|id| Some(**id) != names.self_parameter)
            .filter_map(|id| {
                symbols
                    .get(*id)
                    .map(|symbol| symbol.metadata().name.as_str())
            })
            .collect();
        let generics = if generics.is_empty() {
            String::new()
        } else {
            format!("<{}>", generics.join(", "))
        };
        let ty = DeclaredType::Fn(
            signature.parameters.clone(),
            Box::new(signature.result.clone()),
        );
        let bounds: Vec<_> = signature
            .bounds
            .iter()
            .filter(|(subject, _, _)| {
                !matches!(subject, DeclaredType::Param(id) if Some(*id) == names.self_parameter)
            })
            .map(|(subject, interface, mode)| {
                format!(
                    "{}: {}{}",
                    subject.display_with_symbols(Some(&names)),
                    if *mode == compose_typeinfo::EvidenceMode::Concrete {
                        "concrete "
                    } else {
                        ""
                    },
                    interface.display_with_symbols(Some(&names))
                )
            })
            .collect();
        format!(
            "{}{}{generics}: {}{}",
            if own_self.is_some_and(|(_, mode)| mode == compose_typeinfo::EvidenceMode::Concrete) {
                "concrete fn "
            } else {
                ""
            },
            name,
            ty.display_with_symbols(Some(&names)),
            if bounds.is_empty() {
                String::new()
            } else {
                format!(" where {}", bounds.join(", "))
            },
        )
    }

    /// Finds documentation for the statically selected implementation member.
    fn implementation_documentation(
        report: &FileCheckResult,
        canonical: SymbolId,
        span: Span,
    ) -> Option<&str> {
        let member = report
            .declarations()
            .declared_members()
            .iter()
            .find(|member| member.symbol.symbol() == canonical)?;
        let implementation = report
            .expressions()
            .bodies()
            .values()
            .flat_map(compose_types::TypingResult::evidence)
            .filter_map(|(use_expr, evidence)| {
                let use_span = report.source().expression_ids().get_span(*use_expr)?;
                let use_range = use_span.range()?;
                let range = span.range()?;
                if use_span.id() != span.id()
                    || use_range.start > range.start
                    || use_range.end < range.end
                {
                    return None;
                }
                let implementation = evidence.iter().find_map(|evidence| {
                    matches!(
                        (&member.owner, &evidence.interface),
                        (
                            DeclaredType::App(owner, _),
                            compose_types::Type::App(selected, _),
                        ) if owner == selected
                    )
                    .then(|| evidence.implementation())
                    .flatten()
                })?;
                Some((use_range.len(), implementation))
            })
            .min_by_key(|(length, _)| *length)
            .map(|(_, implementation)| implementation)?;
        let function = report
            .declarations()
            .implementation_members()
            .get(&(implementation, member.name.clone()))?;
        report
            .function(*function)?
            .symbol
            .metadata()
            .documentation
            .as_deref()
    }

    /// Builds hover data for the narrowest literal expression at a position.
    fn literal_hover(&self, report: &FileCheckResult, position: Position) -> Option<HoverTarget> {
        let byte = positions::offset(&self.text, position)?;
        let symbols = report.source().resolution().symbol_table();
        let (span, ty) = report
            .expressions()
            .bodies()
            .values()
            .flat_map(compose_types::TypingResult::expression_types)
            .filter_map(|(expr, ty)| {
                let span = report.source().expression_ids().get_span(*expr)?;
                let range = span.range()?;
                let text = self.source.span_text(span)?.trim();
                let literal = text == "true" || text == "false" || text.parse::<i64>().is_ok();
                (literal && range.contains(&byte)).then_some((span, ty))
            })
            .min_by_key(|(span, _)| span.len())?;
        Some(HoverTarget {
            span,
            value: ty.display_with_symbols(Some(symbols)).to_string(),
            documentation: None,
        })
    }

    /// Combines type text, documentation, and coercion information into LSP markup.
    fn hover_contents(report: &FileCheckResult, target: &HoverTarget) -> HoverContents {
        let coercion = report
            .source()
            .expression_ids()
            .get_expr_id(target.span)
            .and_then(|expr| {
                report
                    .expressions()
                    .bodies()
                    .values()
                    .find_map(|body| body.coercions().get(&expr))
            })
            .map(|conversion| {
                let interface = conversion.interface();
                format!("\n\nCoerced to `{interface}` using its implementation.")
            });
        match (&target.documentation, coercion) {
            (documentation, Some(coercion)) => HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: format!(
                    "```compose\n{}\n```{coercion}{}",
                    target.value,
                    documentation
                        .as_ref()
                        .filter(|documentation| !documentation.is_empty())
                        .map_or(String::new(), |documentation| format!(
                            "\n\n{documentation}"
                        ))
                ),
            }),
            (Some(documentation), None) if !documentation.is_empty() => {
                HoverContents::Markup(MarkupContent {
                    kind: MarkupKind::Markdown,
                    value: format!("```compose\n{}\n```\n\n{documentation}", target.value),
                })
            }
            _ => HoverContents::Scalar(MarkedString::LanguageString(LanguageString {
                language: "compose".into(),
                value: target.value.clone(),
            })),
        }
    }

    /// Collects references to the resolved symbol at a position.
    pub(crate) fn references(
        &self,
        position: Position,
        include_declaration: bool,
    ) -> Vec<Location> {
        let Some((_, symbol)) = self.symbol_at(position) else {
            return vec![];
        };
        let Some(report) = &self.report else {
            return vec![];
        };
        let mut locations: Vec<_> = report
            .source()
            .resolution()
            .usages()
            .iter()
            .filter(|usage| usage.symbol_id == symbol)
            .filter_map(|usage| {
                self.location(report.source().expression_ids().get_span(usage.expr_id)?)
            })
            .collect();
        if include_declaration {
            locations.extend(self.definition_of(symbol));
        }
        locations.sort_by_key(|l| (l.uri.as_str().to_owned(), l.range.start, l.range.end));
        locations.dedup();
        locations
    }

    /// Converts compiler fixes overlapping a range into quick-fix code actions.
    pub(crate) fn code_actions(
        &self,
        range: Range,
        versioned: bool,
        related: bool,
    ) -> Vec<CodeAction> {
        let mut actions = Vec::new();
        for diagnostic in &self.diagnostics {
            let Some(lsp_diagnostic) = self.diagnostic(diagnostic, related) else {
                continue;
            };
            if lsp_diagnostic.range.start > range.end || range.start > lsp_diagnostic.range.end {
                continue;
            }
            for fix in &diagnostic.fixes {
                let Some(edit) = self.fix_edit(fix) else {
                    continue;
                };
                let workspace_edit = if versioned {
                    WorkspaceEdit {
                        document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
                            text_document: OptionalVersionedTextDocumentIdentifier {
                                uri: self.uri.clone(),
                                version: Some(self.version),
                            },
                            edits: vec![OneOf::Left(edit)],
                        }])),
                        ..WorkspaceEdit::default()
                    }
                } else {
                    WorkspaceEdit {
                        changes: Some([(self.uri.clone(), vec![edit])].into()),
                        ..WorkspaceEdit::default()
                    }
                };
                actions.push(CodeAction {
                    title: fix.message.to_string(),
                    kind: Some(CodeActionKind::QUICKFIX),
                    diagnostics: Some(vec![lsp_diagnostic.clone()]),
                    edit: Some(workspace_edit),
                    ..CodeAction::default()
                });
            }
        }
        actions
    }

    /// Converts a validated compiler patch into one LSP text edit.
    fn fix_edit(&self, fix: &Fix) -> Option<TextEdit> {
        let range = self.span_range(fix.span)?;
        let bytes = fix.span.range()?;
        let mut engine = PatchEngine::new();
        if fix.patches.is_empty() {
            return None;
        }
        for patch in &fix.patches {
            let patch_range = match patch {
                Patch::Insert { at, .. } => *at..*at,
                Patch::Replace { range, .. } | Patch::Delete { range } => range.clone(),
            };
            if patch_range.start < bytes.start || patch_range.end > bytes.end {
                return None;
            }
            // Reject invalid byte boundaries before the patch engine slices text.
            self.text.get(patch_range)?;
            engine.add_patch(patch.clone());
        }
        // Apply against the full source to preserve absolute compiler offsets.
        // Collapse to one replacement so coincident insertions retain their ordering.
        let patched = engine.apply_all(&self.text).ok()?;
        let end = patched.len().checked_sub(self.text.len() - bytes.end)?;
        Some(TextEdit::new(
            range,
            patched.get(bytes.start..end)?.to_string(),
        ))
    }
}

#[cfg(test)]
#[allow(
    clippy::cast_possible_truncation,
    clippy::unwrap_used,
    reason = "compact fixture setup uses known short source offsets and infallible literals"
)]
mod tests {
    use super::*;

    fn document(text: &str) -> Document {
        Document::new(
            FileId::new("file:///analysis.cmps"),
            "file:///analysis.cmps".parse().expect("uri"),
            3,
            text.into(),
            &Library::default(),
        )
        .expect("analysis")
    }

    #[test]
    fn rename_respects_shadowing_and_captures() {
        let text = "fn main() { let value = 1; { let value = 2; value; }; let closure = () => value; value; }";
        let document = document(text);
        let locations = document
            .rename_locations(
                positions::position(
                    text,
                    text.rfind("value").expect("rename test setup or result"),
                )
                .expect("rename test setup or result"),
            )
            .expect("rename test setup or result");
        let starts: Vec<_> = locations
            .iter()
            .map(|location| location.range.start.character)
            .collect();
        assert_eq!(
            starts,
            vec![
                text.find("value = 1").expect("outer binding") as u32,
                text.find("=> value").expect("rename test setup or result") as u32 + 3,
                text.rfind("value").expect("rename test setup or result") as u32
            ]
        );
        let inner = document
            .rename_locations(
                positions::position(
                    text,
                    text.find("value = 2").expect("rename test setup or result"),
                )
                .expect("rename test setup or result"),
            )
            .expect("rename test setup or result");
        assert_eq!(inner.len(), 2);
    }

    #[test]
    fn rename_functions_parameters_generics_and_types() {
        let text = "fn main() { class Label {} fn identity<T>(value: T) -> T { value } let label: Label = Label{}; identity(label); }";
        let document = document(text);
        for (name, count) in [("identity", 2), ("T>", 3), ("value", 2), ("Label", 3)] {
            let locations = document
                .rename_locations(
                    positions::position(
                        text,
                        text.find(name).expect("rename test setup or result"),
                    )
                    .expect("rename test setup or result"),
                )
                .expect("rename test setup or result");
            assert_eq!(locations.len(), count, "{name}: {locations:?}");
        }
    }

    #[test]
    fn rename_expands_shorthand_without_changing_keys_or_fields() {
        let text = "fn main() { class Label { value: Int } class Pair { value: Int, other: Int } let value = 1; let label = Label{value}; let pair = Pair{value, other: value}; }";
        let document = document(text);
        let locations = document
            .rename_locations(
                positions::position(text, text.find("value =").expect("binding"))
                    .expect("position"),
            )
            .expect("renameable");
        assert_eq!(locations.len(), 4);
        let mut renamed = text.to_owned();
        for location in locations.iter().rev() {
            let edit = document.rename_edit(location, "renamed", false);
            let start = positions::offset(text, edit.range.start).expect("start");
            let end = positions::offset(text, edit.range.end).expect("end");
            renamed.replace_range(start..end, &edit.new_text);
        }
        assert_eq!(
            renamed,
            "fn main() { class Label { value: Int } class Pair { value: Int, other: Int } let renamed = 1; let label = Label{value: renamed}; let pair = Pair{value: renamed, other: renamed}; }"
        );
        // Expanded shorthand remains valid production source.
        let checked = super::Document::new(
            FileId::new("untitled:renamed"),
            "untitled:renamed".parse().expect("uri"),
            1,
            renamed,
            &Library::default(),
        )
        .expect("analysis")
        .diagnostics(false);
        assert!(checked.is_empty(), "{checked:?}");
    }

    #[test]
    fn rename_rejects_non_names() {
        let text = "fn main() { class Label { value: Int } impl Label { fn read(self) -> Int { self.value } } let label = Label{value: 1}; label.read(); missing; }";
        let document = document(text);
        for needle in ["self)", "missing", "1}"] {
            assert!(
                document
                    .prepare_rename(
                        positions::position(
                            text,
                            text.find(needle).expect("rename test setup or result")
                        )
                        .expect("rename test setup or result")
                    )
                    .is_none(),
                "{needle}"
            );
        }
        for name in [
            "", "_", "let", "fn", "self", "new name", "value;", "1value", " value", "value ",
        ] {
            assert!(!document.valid_identifier(name), "{name}");
        }
        for name in ["renamed", "_value", "café"] {
            assert!(document.valid_identifier(name), "{name}");
        }
    }

    fn renamed(text: &str, needle: &str, new_name: &str) -> String {
        let document = document(text);
        let position =
            positions::position(text, text.find(needle).expect("rename token")).expect("position");
        let locations = document.rename_locations(position).expect("renameable");
        let field = document.rename_is_field(position);
        let mut result = text.to_owned();
        for location in locations.iter().rev() {
            let edit = document.rename_edit(location, new_name, field);
            result.replace_range(
                positions::offset(text, edit.range.start).expect("start")
                    ..positions::offset(text, edit.range.end).expect("end"),
                &edit.new_text,
            );
        }
        result
    }

    #[test]
    fn field_rename_preserves_shorthand_values_and_other_classes() {
        let text = "fn main() { class Label { value: Int } class Other { value: Int } let value = 1; let label = Label{value}; let other = Other{value}; label.value; other.value; }";
        let result = renamed(text, "value: Int", "count");
        assert_eq!(
            result,
            "fn main() { class Label { count: Int } class Other { value: Int } let value = 1; let label = Label{count: value}; let other = Other{value}; label.count; other.value; }"
        );
        assert_eq!(document(&result).diagnostics(false), Vec::new());
        assert_eq!(renamed(text, "value; other.value", "count"), result);
    }

    #[test]
    fn inherent_method_rename_covers_receivers_and_qualified_calls() {
        let text = "fn main() { class Label {} impl Label { fn read(self) -> Int { 1 } } class Other {} impl Other { fn read(self) -> Int { 2 } } let label = Label{}; label.read(); Label::read(label); let other = Other{}; other.read(); }";
        let result = renamed(text, "read(self)", "inspect");
        assert_eq!(
            result,
            "fn main() { class Label {} impl Label { fn inspect(self) -> Int { 1 } } class Other {} impl Other { fn read(self) -> Int { 2 } } let label = Label{}; label.inspect(); Label::inspect(label); let other = Other{}; other.read(); }"
        );
        assert_eq!(document(&result).diagnostics(false), Vec::new());
        assert_eq!(renamed(text, "read(); Label", "inspect"), result);
    }

    #[test]
    fn interface_method_rename_coordinates_contract_implementations_and_dispatch() {
        let text = "fn main() { interface Named { fn name(self) -> String; } class A {} class B {} impl Named for A { fn name(self) -> String { \"a\" } } impl Named for B { fn name(self) -> String { \"b\" } } fn inspect<T>(x:T) where T: Named { x.name(); } let a = A{}; a.name(); let erased: Named = a; erased.name(); }";
        assert_eq!(document(text).diagnostics(false), Vec::new());
        let result = renamed(text, "name(self)", "label");
        assert_eq!(result, text.replace("name(", "label("));
        assert_eq!(document(&result).diagnostics(false), Vec::new());
        assert_eq!(
            renamed(text, "name(self) -> String { \"a\"", "label"),
            result
        );
        assert_eq!(renamed(text, "name(); let erased", "label"), result);
        let foreign =
            "class Label {} impl Display for Label { fn display(self) -> String { \"label\" } }";
        assert!(
            document(foreign)
                .prepare_rename(
                    positions::position(foreign, foreign.find("display").expect("method"))
                        .expect("position")
                )
                .is_none()
        );
    }

    #[test]
    fn completions_distinguish_dynamic_and_concrete_interface_bounds() {
        let contract = "interface Named { fn name(self) -> String; concrete fn same(self,other:Self) -> Bool; } ";
        for (body, expected) in [
            (
                "fn inspect<T>(x:T) where T: Named { x.name(); }",
                vec!["into", "name"],
            ),
            (
                "fn inspect<T>(x:T) where T: concrete Named { x.name(); }",
                vec!["into", "name", "same"],
            ),
            ("fn inspect(x:Named) { x.name(); }", vec!["into", "name"]),
        ] {
            let text = format!("{contract}{body}");
            let cursor = text.rfind("x.name").unwrap() + 2;
            let document = document(&text);
            let items = document.completion(positions::position(&text, cursor).unwrap());
            let names: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
            assert_eq!(names, expected, "{body}");
        }
    }

    #[test]
    fn hover_explains_concrete_contract_and_bound() {
        let text = "fn main() { interface Named { concrete fn same(self,other:Self) -> Bool; } fn inspect<T>(x:T) where T: concrete Named {} }";
        let document = document(text);
        let hover = document
            .hover(positions::position(text, text.find("same").unwrap()).unwrap())
            .unwrap();
        let value = serde_json::to_string(&hover).unwrap();
        assert!(
            value.contains("concrete fn same") && value.contains("Self"),
            "{value}"
        );
        let hover = document
            .hover(positions::position(text, text.find("inspect").unwrap()).unwrap())
            .unwrap();
        let value = serde_json::to_string(&hover).unwrap();
        assert!(value.contains("where T: concrete Named"), "{value}");
    }

    #[test]
    fn implementation_documentation_requires_a_statically_selected_witness() {
        let text = "interface Named {\n/// The name contract.\nfn name(self) -> String;\n}\nclass Label {}\nimpl Named for Label {\n/// Label-specific documentation.\nfn name(self) -> String { \"label\" }\n}\nfn main() { let label = Label{}; label.name(); let erased:Named = label; erased.name(); }";
        let document = document(text);
        let direct = document
            .hover(positions::position(text, text.find("label.name").unwrap() + 6).unwrap())
            .unwrap();
        let direct = serde_json::to_string(&direct).unwrap();
        assert!(
            direct.contains("name contract") && direct.contains("Label-specific"),
            "{direct}"
        );
        let erased = document
            .hover(positions::position(text, text.find("erased.name").unwrap() + 7).unwrap())
            .unwrap();
        let erased = serde_json::to_string(&erased).unwrap();
        assert!(
            erased.contains("name contract") && !erased.contains("Label-specific"),
            "{erased}"
        );
    }

    #[test]
    fn warnings_and_related_labels_keep_severity_and_utf16_ranges() {
        let document = document("// 😀 warning\n");
        let span = Span::fake(document.source.id(), 8..15);
        let mut warning = SourceDiagnostic::warning(span, "example warning");
        warning.notes.push("a note".into());
        warning.hints.push("a hint".into());
        warning
            .labels
            .push(compose_syntax::Label::secondary(span, "related location"));
        let diagnostic = document.diagnostic(&warning, true).expect("diagnostic");
        assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::WARNING));
        assert_eq!(
            diagnostic.range,
            Range::new(Position::new(0, 6), Position::new(0, 13))
        );
        assert!(diagnostic.message.contains("a note\nHelp: a hint"));
        assert_eq!(diagnostic.related_information.expect("related").len(), 1);
        let fallback = document.diagnostic(&warning, false).expect("diagnostic");
        assert!(fallback.related_information.is_none());
        assert!(fallback.message.contains("related location"));
    }

    #[test]
    fn fixes_preserve_nonzero_offsets_and_reject_invalid_patches() {
        let document = document("let a = 1; let b = 2;");
        let span = Span::fake(document.source.id(), 11..21);
        let fix = compose_syntax::FixBuilder::new("remove initializer", span)
            .add_patch(Patch::Delete { range: 16..20 })
            .build();
        assert_eq!(document.fix_edit(&fix).expect("edit").new_text, "let b;");
        let invalid = compose_syntax::FixBuilder::new("outside fix span", span)
            .add_patch(Patch::Delete { range: 0..4 })
            .build();
        assert!(document.fix_edit(&invalid).is_none());
    }
}
