use crate::storage::{IdStore, SessionId};
use crate::{DiagnosticId, DiagnosticPayload, OriginKind, Type, TypeDiagnostic, TypePath};
use compose_library::SourceDiagnostic;
use compose_syntax::Label;
use std::fmt;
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
    pub(crate) const fn new(session: SessionId) -> Self {
        Self {
            entries: IdStore::new(session),
        }
    }

    pub(crate) fn next_id(&self) -> DiagnosticId {
        self.entries.next_id()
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

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Int => f.write_str("Int"),
            Self::Bool => f.write_str("Bool"),
            Self::Unit => f.write_str("()"),
            Self::Unknown(_) => f.write_str("Unknown"),
            Self::Param(id) => write!(f, "{id:?}"),
            Self::Vec(element) => write!(f, "Vec<{element}>"),
            Self::Fn(parameters, result) => {
                f.write_str("Fn(")?;
                for (index, parameter) in parameters.iter().enumerate() {
                    if index > 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{parameter}")?;
                }
                write!(f, ") -> {result}")
            }
        }
    }
}

impl TypeDiagnostic {
    /// Presentation only: every recorded failure is converted, never filtered.
    #[must_use]
    pub fn to_source_diagnostic(&self) -> SourceDiagnostic {
        let message = match &self.payload {
            DiagnosticPayload::Mismatch { expected, actual } => {
                format!("expected {expected}, found {actual}")
            }
            DiagnosticPayload::InfiniteType { .. } => "type would contain itself".to_owned(),
            DiagnosticPayload::NotCallable { actual } => {
                format!("cannot call a value of type {actual}")
            }
            DiagnosticPayload::Arity { expected, actual } => {
                format!("expected {expected} arguments, found {actual}")
            }
            DiagnosticPayload::CannotInfer { holes: 1 } => "cannot infer type".to_owned(),
            DiagnosticPayload::CannotInfer { holes } => {
                format!("cannot infer {holes} types at this definition")
            }
        };
        let mut diagnostic = SourceDiagnostic::error(self.origin.span, message);
        diagnostic.label_message = Some(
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
                OriginKind::Definition | OriginKind::Call => "type requirement originates here",
            }
            .into(),
        );
        if let Some(inference) = &self.inference {
            let origin = &inference.origin;
            let subject = origin.subject.as_ref().map_or_else(
                || "the value".to_owned(),
                |subject| format!("`{}`", subject.name),
            );
            let message = match (&origin.kind, &origin.requirement) {
                (OriginKind::Return, Some(requirement)) => format!(
                    "this return infers {subject} as `{}` to match the declared return type",
                    requirement.ty
                ),
                (OriginKind::Annotation, Some(requirement)) => {
                    format!("this annotation infers {subject} as `{}`", requirement.ty)
                }
                _ => format!("type inferred as `{}` here", inference.inferred),
            };
            diagnostic
                .labels
                .push(Label::secondary(origin.span, message));
            add_requirement_label(&mut diagnostic, origin);
        }
        add_requirement_label(&mut diagnostic, &self.origin);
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
        if matches!(self.payload, DiagnosticPayload::CannotInfer { .. }) {
            diagnostic
                .hints
                .push("add a type annotation at this definition".into());
        }
        if !self.path.is_empty() {
            let path: Vec<_> = self
                .path
                .iter()
                .map(|part| match part {
                    TypePath::Element => "vector element".to_owned(),
                    TypePath::Parameter(index) => format!("function parameter {}", index + 1),
                    TypePath::Return => "function return".to_owned(),
                })
                .collect();
            diagnostic
                .notes
                .push(format!("conflict within {}", path.join(" / ")).into());
        }
        diagnostic
    }
}

/// Written requirements are context, distinct from the single inference site.
fn add_requirement_label(diagnostic: &mut SourceDiagnostic, origin: &crate::Origin) {
    if let Some(requirement) = &origin.requirement {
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
