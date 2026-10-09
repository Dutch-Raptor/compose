//! Accumulation of non-fatal runtime diagnostics.
//!
//! [`Sink`] keeps warnings and errors separate and lets each consumer take the
//! accumulated collection without cloning it.

use crate::diag::SourceDiagnostic;
use ecow::EcoVec;
use std::fmt::Debug;

#[derive(Default, Debug, Clone)]
pub struct Sink {
    warnings: EcoVec<SourceDiagnostic>,
    errors: EcoVec<SourceDiagnostic>,
}

impl Sink {
    pub(crate) fn warn(&mut self, warning: SourceDiagnostic) {
        self.warnings.push(warning);
    }

    pub fn take_warnings(&mut self) -> EcoVec<SourceDiagnostic> {
        std::mem::take(&mut self.warnings)
    }

    pub fn error(&mut self, error: SourceDiagnostic) {
        self.errors.push(error);
    }

    pub fn take_errors(&mut self) -> EcoVec<SourceDiagnostic> {
        std::mem::take(&mut self.errors)
    }

    pub fn warnings(&self) -> &[SourceDiagnostic] {
        &self.warnings
    }

    pub fn errors(&self) -> &[SourceDiagnostic] {
        &self.errors
    }
}
