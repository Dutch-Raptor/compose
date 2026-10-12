//! File diagnostics allocate recovery identities and validate root-cause routes.

use super::{CheckDiagnostic, DeclaredType, DiagnosticId, FileDiagnostics, SourceDiagnostic};
use crate::storage::IdStore;
use compose_resolve::ExprId;
use compose_syntax::{Fix, Label, Span};
use std::collections::BTreeMap;

/// File-owned errors and presentation metadata, independent of declarations.
pub(crate) struct DiagnosticState {
    errors: IdStore<DiagnosticId, SourceDiagnostic>,
    roots: BTreeMap<ExprId, DiagnosticId>,
    warnings: Vec<SourceDiagnostic>,
    ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
}

impl DiagnosticState {
    /// Starts a file diagnostic session with parser warnings.
    pub(super) fn new(warnings: Vec<SourceDiagnostic>) -> Self {
        Self {
            errors: IdStore::new(),
            roots: BTreeMap::new(),
            warnings,
            ordinary_bound_sites: vec![],
        }
    }

    /// Allocates an error's recovery identity in this file session.
    pub(crate) fn record(&mut self, diagnostic: SourceDiagnostic) -> DiagnosticId {
        self.errors.push(diagnostic)
    }

    /// Associates an expression with an error owned by this session.
    pub(super) fn associate_root(&mut self, expression: ExprId, cause: DiagnosticId) {
        self.errors.validate(cause);
        self.roots.insert(expression, cause);
    }

    /// Returns a previously reported root cause for a source expression.
    pub(crate) fn root(&self, expression: ExprId) -> Option<&DiagnosticId> {
        self.roots.get(&expression)
    }

    /// Retains a non-fatal diagnostic for policy filtering at completion.
    pub(crate) fn warn(&mut self, warning: SourceDiagnostic) {
        if !self
            .warnings
            .iter()
            .any(|existing| existing.span == warning.span && existing.code == warning.code)
        {
            self.warnings.push(warning);
        }
    }

    /// Retains the source site of a dynamic-only bound for diagnostic explanation.
    pub(super) fn ordinary_bound(
        &mut self,
        target: DeclaredType,
        interface: DeclaredType,
        span: Span,
    ) {
        self.ordinary_bound_sites.push((target, interface, span));
    }

    /// Adds supporting source provenance to a retained diagnostic.
    pub(super) fn label(&mut self, id: DiagnosticId, label: Label) {
        self.errors[id].labels.push(label);
    }

    /// Adds an authored repair to a retained diagnostic.
    pub(super) fn fix(&mut self, id: DiagnosticId, fix: Fix) {
        self.errors[id].fixes.push(fix);
    }

    /// Merges body diagnostics by identity and applies warning policy once.
    pub(super) fn finish(
        self,
        bodies: &BTreeMap<ExprId, crate::TypingResult>,
        declarations: &[crate::TypeDiagnostic],
        policy: &compose_library::diag::DiagnosticPolicy,
    ) -> FileDiagnostics {
        let mut errors: BTreeMap<_, _> = self
            .errors
            .iter()
            .map(|(id, d)| (id, CheckDiagnostic::Frontend(d.clone())))
            .collect();
        for diagnostic in bodies
            .values()
            .flat_map(|body| body.diagnostics().iter())
            .chain(declarations.iter())
        {
            errors.insert(
                diagnostic.id,
                CheckDiagnostic::Typing(Box::new(diagnostic.clone())),
            );
        }
        FileDiagnostics::new(
            self.ordinary_bound_sites,
            errors,
            self.warnings
                .into_iter()
                .filter(|w| policy.allows(w))
                .collect(),
        )
    }
}
