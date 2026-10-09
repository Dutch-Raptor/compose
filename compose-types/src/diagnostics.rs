//! Body-owned diagnostic storage and presentation adaptation.

use crate::storage::IdStore;
use crate::{DiagnosticId, DiagnosticPayload, OriginKind, Type, TypeDiagnostic};
use compose_library::SourceDiagnostic;
use compose_resolve::symbol::SymbolTable;
use compose_syntax::Label;
use std::ops::Index;

/// A body's diagnostics in emission order, indexed by opaque [`DiagnosticId`].
///
/// Use [`Self::as_slice`] for ordered inspection, or follow an Unknown's causes
/// directly with `diagnostics[id]`. An ID from another body panics on lookup.
/// Variable IDs cannot accidentally index this collection:
///
/// ```compile_fail
/// use compose_types::{Diagnostics, TyVarId};
/// fn wrong_id(diagnostics: &Diagnostics, variable: TyVarId) {
///     let _ = &diagnostics[variable];
/// }
/// ```
#[derive(Debug)]
pub struct Diagnostics {
    entries: IdStore<DiagnosticId, TypeDiagnostic>,
}

impl Diagnostics {
    pub(crate) fn new() -> Self {
        Self {
            entries: IdStore::new(),
        }
    }

    pub(crate) fn next_id(&self) -> DiagnosticId {
        self.entries.next_id()
    }

    pub(crate) fn set_inference_context(&mut self, id: DiagnosticId, ty: Type) {
        let DiagnosticPayload::CannotInfer { inferred, .. } = &mut self.entries[id].payload else {
            unreachable!("only annotation requests have inference contexts");
        };
        *inferred = Some(ty);
    }

    pub(crate) fn set_annotation_suggestion(
        &mut self,
        id: DiagnosticId,
        suggestion: crate::AnnotationSuggestion,
    ) {
        let DiagnosticPayload::CannotInfer { annotation, .. } = &mut self.entries[id].payload
        else {
            unreachable!("only annotation requests have suggestions");
        };
        *annotation = Some(suggestion);
    }

    pub(crate) fn push(&mut self, diagnostic: TypeDiagnostic) {
        assert_eq!(
            diagnostic.id,
            self.entries.next_id(),
            "diagnostics must be inserted in order"
        );
        self.entries.push(diagnostic);
    }

    /// Diagnostics in emission order; positions here are sequence positions, not IDs.
    #[must_use]
    pub fn as_slice(&self) -> &[TypeDiagnostic] {
        self.entries.as_slice()
    }

    /// Number of emitted diagnostics.
    #[must_use]
    pub fn len(&self) -> usize {
        self.as_slice().len()
    }

    /// Whether the body produced no diagnostics.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.as_slice().is_empty()
    }

    /// Visit diagnostics in emission order.
    pub fn iter(&self) -> std::slice::Iter<'_, TypeDiagnostic> {
        self.as_slice().iter()
    }
}

impl Index<DiagnosticId> for Diagnostics {
    type Output = TypeDiagnostic;

    fn index(&self, id: DiagnosticId) -> &Self::Output {
        &self.entries[id]
    }
}

impl<'a> IntoIterator for &'a Diagnostics {
    type Item = &'a TypeDiagnostic;
    type IntoIter = std::slice::Iter<'a, TypeDiagnostic>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl TypeDiagnostic {
    /// Presentation only: every recorded failure is converted, never filtered.
    #[must_use]
    pub fn to_source_diagnostic(&self) -> SourceDiagnostic {
        self.render(None)
    }

    /// Render with source names from the owning file's resolution result.
    #[must_use]
    pub fn to_source_diagnostic_with_symbols(&self, symbols: &SymbolTable) -> SourceDiagnostic {
        self.render(Some(symbols))
    }

    fn render(&self, symbols: Option<&SymbolTable>) -> SourceDiagnostic {
        let mut diagnostic = SourceDiagnostic::error(self.origin.span, self.message(symbols));
        diagnostic.label_message = Some(self.origin_label().into());
        self.add_missing_implementation_hint(&mut diagnostic, symbols);
        self.add_inference_evidence(&mut diagnostic, symbols);
        add_requirement_label(&mut diagnostic, &self.origin);
        self.add_call_context(&mut diagnostic);
        self.add_annotation_advice(&mut diagnostic, symbols);
        self.add_mismatch_note(&mut diagnostic, symbols);
        diagnostic
    }

    fn message(&self, symbols: Option<&SymbolTable>) -> String {
        match &self.payload {
            DiagnosticPayload::MissingImplementation {
                actual,
                interface,
                concrete,
                failure,
            } => format!(
                "{} does not implement {}{}{}",
                actual.display_with_symbols(symbols),
                if *concrete { "concrete " } else { "" },
                interface.display_with_symbols(symbols),
                match failure {
                    compose_typeinfo::EvidenceFailure::Cycle =>
                        "; cyclic implementation requirements do not establish a finite proof",
                    compose_typeinfo::EvidenceFailure::Exhausted =>
                        "; implementation search exhausted its supported limit",
                    compose_typeinfo::EvidenceFailure::Missing if *concrete =>
                        "; an ordinary interface bound guarantees only its dynamic members",
                    compose_typeinfo::EvidenceFailure::Missing => "",
                }
            ),
            DiagnosticPayload::Mismatch { expected, actual } => {
                let expected = expected.at_path(&self.path).expect("valid mismatch path");
                let actual = actual.at_path(&self.path).expect("valid mismatch path");
                format!(
                    "expected {}, found {}",
                    expected.display_with_symbols(symbols),
                    actual.display_with_symbols(symbols)
                )
            }
            DiagnosticPayload::InfiniteType { .. } => "type would contain itself".to_owned(),
            DiagnosticPayload::NotCallable { actual } => {
                format!(
                    "cannot call a value of type {}",
                    actual.display_with_symbols(symbols)
                )
            }
            DiagnosticPayload::Arity { expected, actual } => {
                format!("expected {expected} arguments, found {actual}")
            }
            DiagnosticPayload::CannotInfer { holes: 1, .. } => "cannot infer type".to_owned(),
            DiagnosticPayload::CannotInfer { holes, .. } => {
                format!("cannot infer {holes} types at this definition")
            }
        }
    }

    const fn origin_label(&self) -> &'static str {
        match self.origin.kind {
            OriginKind::BranchResult {
                implicit_else: true,
                ..
            } => "this branch must match the implicit () alternative",
            OriginKind::BranchResult { .. } => "incompatible branch result",
            OriginKind::Return => "incompatible return value",
            OriginKind::Argument { .. } => "incompatible argument",
            OriginKind::Condition => "condition must be Bool",
            OriginKind::Assignment => "incompatible assignment",
            OriginKind::Annotation => "initializer does not match this annotation",
            OriginKind::Definition | OriginKind::Call | OriginKind::Declaration => {
                "type requirement originates here"
            }
        }
    }

    fn add_missing_implementation_hint(
        &self,
        diagnostic: &mut SourceDiagnostic,
        symbols: Option<&SymbolTable>,
    ) {
        if let DiagnosticPayload::MissingImplementation {
            actual,
            interface,
            concrete: true,
            failure: compose_typeinfo::EvidenceFailure::Missing,
        } = &self.payload
        {
            if matches!(actual, Type::Param(_)) {
                diagnostic.hints.push(
                    format!(
                        "require `{}: concrete {}` on this particular interface bound",
                        actual.display_with_symbols(symbols),
                        interface.display_with_symbols(symbols)
                    )
                    .into(),
                );
            } else if matches!((actual,interface),(Type::App(a,_),Type::App(b,_)) if a == b) {
                diagnostic.hints.push("preserve the receiver's original type through a generic parameter with a concrete bound; an erased value cannot recover access to its original concrete members".into());
            }
        }
    }

    fn add_inference_evidence(
        &self,
        diagnostic: &mut SourceDiagnostic,
        symbols: Option<&SymbolTable>,
    ) {
        if let Some(inference) = &self.inference {
            let origin = &inference.origin;
            let subject = origin.subject.as_ref().map_or_else(
                || "the value".to_owned(),
                |subject| format!("`{}`", subject.name),
            );
            let message = match (&origin.kind, &origin.requirement) {
                (OriginKind::Declaration, Some(requirement)) => {
                    format!(
                        "type declared as `{}` here",
                        requirement.ty.display_with_symbols(symbols)
                    )
                }
                (OriginKind::Return, Some(requirement)) => format!(
                    "this return infers {subject} as `{}` to match the declared return type",
                    requirement.ty.display_with_symbols(symbols)
                ),
                (OriginKind::Annotation, Some(requirement)) => {
                    format!(
                        "this annotation infers {subject} as `{}`",
                        requirement.ty.display_with_symbols(symbols)
                    )
                }
                _ => format!(
                    "type inferred as `{}` here",
                    inference.inferred.display_with_symbols(symbols)
                ),
            };
            diagnostic
                .labels
                .push(Label::secondary(origin.span, message));
            add_requirement_label(diagnostic, origin);
        }
    }

    fn add_call_context(&self, diagnostic: &mut SourceDiagnostic) {
        // Argument checks and argument-count checks describe the enclosing call.
        // A non-callable value fails before there is an argument list to check.
        if (matches!(self.origin.kind, OriginKind::Argument { .. })
            || matches!(self.payload, DiagnosticPayload::Arity { .. }))
            && let Some(call) = self.origin.call_site
        {
            let message = match call.kind {
                crate::CallableKind::Function => "arguments to this function are incorrect",
                crate::CallableKind::Method => "arguments to this method are incorrect",
            };
            diagnostic
                .labels
                .push(Label::secondary(call.callee, message));
        }
    }

    fn add_annotation_advice(
        &self,
        diagnostic: &mut SourceDiagnostic,
        symbols: Option<&SymbolTable>,
    ) {
        if let DiagnosticPayload::CannotInfer {
            inferred,
            annotation,
            ..
        } = &self.payload
        {
            let paths = inferred
                .as_ref()
                .map(|ty| ty.unknown_paths(|u| u.causes.contains(&self.id)))
                .unwrap_or_default();
            if let Some(ty) = inferred.as_ref().filter(|_| !paths.is_empty()) {
                let mut hole_names = std::collections::BTreeMap::new();
                for path in &paths {
                    let Some(Type::Unknown(unknown)) = ty.at_path(path) else {
                        continue;
                    };
                    let next = hole_names.len() + 1;
                    hole_names.entry(unknown.variable).or_insert(next);
                }
                diagnostic.label_message = Some(
                    format!(
                        "partially inferred type: `{}`",
                        ty.display_with_hole_names(symbols, &|u| {
                            if u.causes().contains(&self.id) {
                                hole_names.get(&u.variable).copied()
                            } else {
                                None
                            }
                        })
                    )
                    .into(),
                );
            } else {
                diagnostic.label_message = Some("type annotation needed here".into());
            }
            let fix = annotation.as_ref().and_then(|suggestion| {
                let snippet = annotation_snippet(&suggestion.ty, self.id, symbols)?;
                let mut builder = compose_syntax::FixBuilder::new(
                    format!("give `{}` an explicit type", suggestion.site.name),
                    suggestion.site.declaration_span,
                );
                builder
                    .insert_snippet_after(&suggestion.site.name_span, snippet)
                    .ok()?;
                diagnostic.labels.push(Label::secondary(
                    suggestion.site.name_span,
                    "add a type annotation to this binding",
                ));
                Some(builder.build())
            });
            if let Some(fix) = fix {
                diagnostic.fixes.push(fix);
            } else {
                diagnostic
                    .hints
                    .push("add a type annotation at this definition".into());
            }
        }
    }

    fn add_mismatch_note(&self, diagnostic: &mut SourceDiagnostic, symbols: Option<&SymbolTable>) {
        if !self.path.is_empty()
            && let DiagnosticPayload::Mismatch { expected, actual } = &self.payload
        {
            // Align the types after the source renderer's `note: ` prefix.
            diagnostic.notes.push(
                format!(
                    "expected type `{}`\n         found type `{}`",
                    expected.display_with_symbols(symbols),
                    actual.display_with_symbols(symbols)
                )
                .into(),
            );
        }
    }
}

fn annotation_snippet(
    ty: &Type,
    cause: DiagnosticId,
    symbols: Option<&SymbolTable>,
) -> Option<compose_syntax::Snippet> {
    use std::{collections::BTreeMap, num::NonZeroU32};
    fn write(
        ty: &Type,
        cause: DiagnosticId,
        symbols: Option<&SymbolTable>,
        snippet: &mut compose_syntax::Snippet,
        holes: &mut BTreeMap<crate::TyVarId, NonZeroU32>,
    ) -> Option<()> {
        match ty {
            Type::Unknown(unknown) => {
                if unknown.causes() != [cause] {
                    return None;
                }
                let next = NonZeroU32::new(u32::try_from(holes.len() + 1).ok()?)?;
                let tab_stop = *holes.entry(unknown.variable).or_insert(next);
                let declared_name = unknown
                    .parameter
                    .and_then(|id| symbols?.get(id))
                    .map(|symbol| symbol.metadata().name.as_str());
                let fallback_name;
                let name = if let Some(name) = declared_name {
                    name
                } else {
                    fallback_name = format!("T{tab_stop}");
                    &fallback_name
                };
                snippet.push_placeholder(tab_stop, name);
            }
            Type::App(name, args) => {
                snippet.push_text(&name.to_string());
                if !args.is_empty() {
                    snippet.push_text("<");
                    for (index, arg) in args.iter().enumerate() {
                        if index > 0 {
                            snippet.push_text(", ");
                        }
                        write(arg, cause, symbols, snippet, holes)?;
                    }
                    snippet.push_text(">");
                }
            }
            Type::Fn(parameters, result) => {
                snippet.push_text("Fn(");
                for (index, parameter) in parameters.iter().enumerate() {
                    if index > 0 {
                        snippet.push_text(", ");
                    }
                    if parameter.mode == compose_typeinfo::ParameterMode::Variadic {
                        snippet.push_text("...");
                    }
                    if parameter.mode == compose_typeinfo::ParameterMode::OptionalNamed {
                        snippet.push_text(parameter.name.as_deref().unwrap_or("_"));
                        snippet.push_text("?: ");
                    }
                    write(&parameter.ty, cause, symbols, snippet, holes)?;
                }
                snippet.push_text(") -> ");
                write(result, cause, symbols, snippet, holes)?;
            }
            Type::Param(id) => snippet.push_text(&symbols?.get(id)?.metadata().name),
            _ => snippet.push_text(&ty.to_string()),
        }
        Some(())
    }
    let mut snippet = compose_syntax::Snippet::default();
    snippet.push_text(": ");
    write(ty, cause, symbols, &mut snippet, &mut BTreeMap::new())?;
    Some(snippet)
}

/// Written requirements are context, distinct from the single inference site.
fn add_requirement_label(diagnostic: &mut SourceDiagnostic, origin: &crate::Origin) {
    if let Some(requirement) = &origin.requirement {
        // The establishment label already describes a declaration at this span.
        if requirement.span == origin.span {
            return;
        }
        let message = match origin.kind {
            OriginKind::Return => "declared return type",
            OriginKind::Annotation => "type annotation",
            OriginKind::Argument { .. } => "declared parameter type",
            _ => "declared type requirement",
        };
        diagnostic
            .labels
            .push(Label::secondary(requirement.span, message));
    }
}
