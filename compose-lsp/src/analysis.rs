use crate::positions;
use compose_library::diag::{FileError, FileResult, Severity};
use compose_library::{Library, SourceDiagnostic, World};
use compose_resolve::{ExprId, SymbolId, symbol::SymbolKind};
use compose_syntax::{FileId, Fix, Patch, PatchEngine, Source, Span};
use compose_types::{DeclaredType, FileCheckResult};
use lsp_types::{
    CodeAction, CodeActionKind, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity,
    DocumentChanges, Hover, HoverContents, LanguageString, Location, MarkedString, MarkupContent,
    MarkupKind, NumberOrString, OneOf, OptionalVersionedTextDocumentIdentifier, Position, Range,
    TextDocumentEdit, TextEdit, Uri, WorkspaceEdit,
};
use std::io::{Read, Write};

struct EditorWorld<'a> {
    source: Source,
    library: &'a Library,
    modules: Vec<Source>,
}

impl World for EditorWorld<'_> {
    fn entry_point(&self) -> FileId {
        self.source.id()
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

pub(crate) struct Document {
    pub uri: Uri,
    pub version: i32,
    pub text: String,
    source: Source,
    report: Option<FileCheckResult>,
    diagnostics: Vec<SourceDiagnostic>,
    module_sources: Vec<Source>,
}

impl Document {
    pub(crate) fn completion(&self, position: Position) -> Vec<lsp_types::CompletionItem> {
        use compose_syntax::ast::{AstNode, FnItem};
        use compose_typeinfo::EvidenceMode;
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
            .bodies
            .values()
            .flat_map(|body| &body.expression_types)
            .filter_map(|(expr, ty)| {
                let span = report.expression_ids.get_span(*expr)?;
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
        fn enclosing_bounds(
            node: &compose_syntax::SyntaxNode,
            cursor: usize,
            report: &FileCheckResult,
            bounds: &mut Vec<(DeclaredType, DeclaredType, EvidenceMode)>,
        ) {
            if !node
                .span()
                .range()
                .is_some_and(|range| range.start <= cursor && cursor <= range.end)
            {
                return;
            }
            if let Some(item) = node.cast::<FnItem<'_>>() {
                if let Some(symbol) = item
                    .try_name()
                    .and_then(|name| report.expression_ids.get_expr_id(name.span()))
                    .and_then(|expr| report.resolution.expr_to_symbol.get(&expr))
                    .and_then(|symbol| report.signatures.get(symbol))
                {
                    bounds.extend(symbol.bounds.clone());
                }
            }
            for child in node.children() {
                enclosing_bounds(child, cursor, report, bounds);
            }
        }
        enclosing_bounds(self.source.root_node(), cursor, report, &mut bounds);
        let mut items = std::collections::BTreeMap::new();
        for member in report.receiver_members(receiver, &bounds, receiver_span) {
            if !member.name.starts_with(member_prefix) {
                continue;
            }
            let concrete_method = report.is_concrete_member(member);
            let documentation = report
                .resolution
                .symbol_table
                .get(member.symbol)
                .and_then(|symbol| symbol.documentation.as_ref())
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
    pub(crate) fn new(uri: Uri, version: i32, text: String, library: &Library) -> FileResult<Self> {
        // URIs are opaque identities. This also supports unsaved/untitled documents,
        // avoids platform-specific URI-to-path conversion, and never reads disk.
        let source = Source::new(FileId::new(uri.as_str()), text.clone());
        let world = EditorWorld {
            source: source.clone(),
            library,
            modules: Vec::new(),
        };
        let report = compose_types::check_file(&world)?;
        let mut diagnostics = report.source_diagnostics();
        diagnostics.extend(report.warnings.iter().cloned());
        Ok(Self {
            uri,
            version,
            text,
            source,
            report: Some(report),
            diagnostics,
            module_sources: Vec::new(),
        })
    }

    pub(crate) fn linked(
        uri: Uri,
        version: i32,
        source: Source,
        graph: &compose_project::ModuleGraph,
        library: &Library,
    ) -> FileResult<Self> {
        let world = EditorWorld {
            source: graph.modules[0].source.clone(),
            library,
            modules: graph
                .modules
                .iter()
                .map(|module| module.source.clone())
                .collect(),
        };
        let report = compose_types::check_program(&world, graph)?;
        let mut diagnostics = report.source_diagnostics();
        diagnostics.extend(report.warnings.iter().cloned());
        Ok(Self {
            uri,
            version,
            text: source.text().to_owned(),
            source,
            report: Some(report),
            diagnostics,
            module_sources: world.modules,
        })
    }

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

    fn span_range(&self, span: Span) -> Option<Range> {
        if span.id()? != self.source.id() {
            return None;
        }
        positions::range(&self.text, span.range()?)
    }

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

    pub(crate) fn diagnostics(&self, related: bool) -> Vec<Diagnostic> {
        self.diagnostics
            .iter()
            .filter_map(|d| self.diagnostic(d, related))
            .collect()
    }

    fn symbol_at(&self, position: Position) -> Option<(ExprId, SymbolId)> {
        let offset = positions::offset(&self.text, position)?;
        let report = self.report.as_ref()?;
        report
            .resolution
            .expr_to_symbol
            .iter()
            .chain(report.members.iter())
            .filter_map(|(expr, symbol)| {
                let span = report.expression_ids.get_span(*expr)?;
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

    fn definition_of(&self, symbol: SymbolId) -> Option<Location> {
        let report = self.report.as_ref()?;
        let symbol = report.resolution.symbol_table.get(symbol)?;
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
        self.location(report.expression_ids.get_span(origin)?)
    }

    pub(crate) fn definition(&self, position: Position) -> Option<Location> {
        self.definition_of(self.symbol_at(position)?.1)
    }

    pub(crate) fn hover(&self, position: Position) -> Option<Hover> {
        let report = self.report.as_ref()?;
        let symbols = &report.resolution.symbol_table;
        let (span, value, documentation) = if let Some((expr, symbol_id)) = self.symbol_at(position)
        {
            let symbol = symbols.get(symbol_id)?;
            let canonical = symbols.canonical(symbol_id);
            let value = if let Some(signature) = report.signatures.get(&canonical) {
                let own_self =
                    signature
                        .bounds
                        .iter()
                        .find_map(|(subject, interface, mode)| match (subject, interface) {
                            (DeclaredType::Param(parameter), DeclaredType::App(identity, _))
                                if report.interface_self.get(identity) == Some(parameter) =>
                            {
                                Some((*parameter, *mode))
                            }
                            _ => None,
                        });
                struct Names<'a> {
                    symbols: &'a compose_resolve::symbol::SymbolTable,
                    self_parameter: Option<SymbolId>,
                }
                impl compose_typeinfo::SymbolNames for Names<'_> {
                    fn symbol_name(&self, id: SymbolId) -> Option<&str> {
                        if Some(id) == self.self_parameter {
                            Some("Self")
                        } else {
                            self.symbols.get(id).map(|symbol| symbol.name.as_str())
                        }
                    }
                }
                let names = Names {
                    symbols,
                    self_parameter: own_self.map(|(parameter, _)| parameter),
                };
                let generics: Vec<_> = signature
                    .type_parameters
                    .iter()
                    .filter(|id| Some(**id) != names.self_parameter)
                    .filter_map(|id| symbols.get(*id).map(|s| s.name.as_str()))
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
                let bounds: Vec<_> = signature.bounds.iter().filter(|(subject,_,_)| !matches!(subject,DeclaredType::Param(id) if Some(*id) == names.self_parameter)).map(|(subject,interface,mode)| format!("{}: {}{}",subject.display_with_symbols(Some(&names)),if *mode == compose_typeinfo::EvidenceMode::Concrete {"concrete "} else {""},interface.display_with_symbols(Some(&names)))).collect();
                format!(
                    "{}{}{generics}: {}{}",
                    if own_self
                        .is_some_and(|(_, mode)| mode == compose_typeinfo::EvidenceMode::Concrete)
                    {
                        "concrete fn "
                    } else {
                        ""
                    },
                    symbol.name,
                    ty.display_with_symbols(Some(&names)),
                    if bounds.is_empty() {
                        String::new()
                    } else {
                        format!(" where {}", bounds.join(", "))
                    },
                )
            } else if let Some(ty) = report.bodies.values().find_map(|body| {
                body.expression_types
                    .get(&expr)
                    .or_else(|| body.binding_types.get(&symbol_id))
            }) {
                format!(
                    "{}: {}",
                    symbol.name,
                    ty.display_with_symbols(Some(symbols))
                )
            } else if let Some(ty) = report.member_types.get(&symbol_id) {
                format!(
                    "{}: {}",
                    symbol.name,
                    ty.display_with_symbols(Some(symbols))
                )
            } else {
                let kind = if symbol.symbol_kind == SymbolKind::Type {
                    "type"
                } else {
                    return None;
                };
                format!("{kind} {}", symbol.name)
            };
            let span = report.expression_ids.get_span(expr)?;
            let mut documentation = symbol.documentation.as_deref().map(str::to_owned);
            if let Some(member) = report
                .declared_members
                .iter()
                .find(|member| member.symbol == canonical)
            {
                let evidence = report
                    .bodies
                    .values()
                    .flat_map(|body| &body.evidence)
                    .filter_map(|(use_expr, evidence)| {
                        let use_span = report.expression_ids.get_span(*use_expr)?;
                        let use_range = use_span.range()?;
                        let range = span.range()?;
                        if use_span.id() != span.id()
                            || use_range.start > range.start
                            || use_range.end < range.end
                        {
                            return None;
                        }
                        let implementation = evidence.iter().find_map(|evidence| {
                            let interface = match (&member.owner, &evidence.interface) {
                                (
                                    DeclaredType::App(owner, _),
                                    compose_types::Type::App(selected, _),
                                ) if owner == selected => true,
                                _ => false,
                            };
                            interface.then_some(evidence.implementation).flatten()
                        })?;
                        Some((use_range.len(), implementation))
                    })
                    .min_by_key(|(len, _)| *len)
                    .map(|(_, implementation)| implementation);
                if let Some(implementation_docs) = evidence
                    .and_then(|index| {
                        report
                            .implementation_members
                            .get(&(index, member.name.clone()))
                    })
                    .and_then(|symbol| symbols.get(*symbol))
                    .and_then(|symbol| symbol.documentation.as_deref())
                {
                    documentation = Some(format!(
                        "{}{}Implementation:\n\n{implementation_docs}",
                        documentation.as_deref().unwrap_or(""),
                        if documentation.is_some() { "\n\n" } else { "" }
                    ));
                }
            }
            (span, value, documentation)
        } else {
            let byte = positions::offset(&self.text, position)?;
            // Literals have no symbol identity. Match their precise expression span,
            // avoiding broad parent expressions over whitespace or comments.
            let (span, ty) = report
                .bodies
                .values()
                .flat_map(|body| &body.expression_types)
                .filter_map(|(expr, ty)| {
                    let span = report.expression_ids.get_span(*expr)?;
                    let range = span.range()?;
                    let text = self.source.span_text(span)?.trim();
                    let literal = text == "true" || text == "false" || text.parse::<i64>().is_ok();
                    (literal && range.contains(&byte)).then_some((span, ty))
                })
                .min_by_key(|(span, _)| span.len())?;
            (
                span,
                ty.display_with_symbols(Some(symbols)).to_string(),
                None,
            )
        };
        let coercion = report
            .expression_ids
            .get_expr_id(span)
            .and_then(|expr| {
                report
                    .bodies
                    .values()
                    .find_map(|body| body.coercions.get(&expr))
            })
            .map(|(_, interface, _)| {
                format!("\n\nCoerced to `{interface}` using its implementation.")
            });
        let contents = match (documentation, coercion) {
            (documentation, Some(coercion)) => HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: format!(
                    "```compose\n{value}\n```{coercion}{}",
                    documentation
                        .filter(|d| !d.is_empty())
                        .map_or(String::new(), |d| format!("\n\n{d}"))
                ),
            }),
            (Some(documentation), None) if !documentation.is_empty() => {
                HoverContents::Markup(MarkupContent {
                    kind: MarkupKind::Markdown,
                    value: format!("```compose\n{value}\n```\n\n{documentation}"),
                })
            }
            _ => HoverContents::Scalar(MarkedString::LanguageString(LanguageString {
                language: "compose".into(),
                value,
            })),
        };
        Some(Hover {
            contents,
            range: Some(self.span_range(span)?),
        })
    }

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
            .resolution
            .usages
            .iter()
            .filter(|usage| usage.symbol_id == symbol)
            .filter_map(|usage| self.location(report.expression_ids.get_span(usage.expr_id)?))
            .collect();
        if include_declaration {
            locations.extend(self.definition_of(symbol));
        }
        locations.sort_by_key(|l| (l.uri.as_str().to_owned(), l.range.start, l.range.end));
        locations.dedup();
        locations
    }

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
mod tests {
    use super::*;

    fn document(text: &str) -> Document {
        Document::new(
            "file:///analysis.cmps".parse().expect("uri"),
            3,
            text.into(),
            &Library::default(),
        )
        .expect("analysis")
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
        let text = "interface Named { concrete fn same(self,other:Self) -> Bool; } fn inspect<T>(x:T) where T: concrete Named {}";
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
        let text = "interface Named {\n/// The name contract.\nfn name(self) -> String;\n}\nclass Label {}\nimpl Named for Label {\n/// Label-specific documentation.\nfn name(self) -> String { \"label\" }\n}\nlet label = Label{}; label.name(); let erased:Named = label; erased.name();";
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
