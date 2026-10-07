//! Adapter from valid static-analysis output into generic HIR.

use compose_types::CheckedProgram;

mod types;

pub use types::{Error as TypeError, TypeLowerer};

/// Borrowed lowering input whose type proves that static analysis succeeded.
///
/// This adapter intentionally exposes the checked snapshot without inventing
/// fallback semantics. HIR emission is added operation-by-operation once the
/// corresponding normalized semantic facts are exported by static analysis.
pub struct Input<'program> {
    program: &'program CheckedProgram,
}

impl<'program> Input<'program> {
    /// Creates a lowering input from the only accepted compiler seam.
    #[must_use]
    pub const fn new(program: &'program CheckedProgram) -> Self {
        Self { program }
    }

    /// Returns the valid checked program retained by this lowering session.
    #[must_use]
    pub const fn checked_program(&self) -> &'program CheckedProgram {
        self.program
    }
}
