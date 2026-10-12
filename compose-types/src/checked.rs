//! Valid-only ownership seam between static analysis and lowering.

use crate::{FileCheckResult, check_program};
use compose_library::World;
use compose_library::diag::FileResult;
use compose_project::ModuleGraph;

mod calls;
pub use calls::{CheckedCall, CheckedCallTarget};

/// A complete, valid static-analysis result paired with its source snapshot.
///
/// `CheckedProgram` can only be constructed by [`check_checked_program`]. Its
/// private fields prevent recovering or unrelated analysis output from being
/// presented to an executable compiler phase. The retained [`ModuleGraph`] owns
/// the same source snapshots that were used to produce the semantic facts.
pub struct CheckedProgram {
    graph: ModuleGraph,
    report: FileCheckResult,
    /// Complete call decisions, constructed only after the report is valid.
    calls: calls::CheckedCalls,
}

impl CheckedProgram {
    /// Returns complete lowering facts for a checked callable expression.
    #[must_use]
    pub fn call(&self, expression: compose_resolve::ExprId) -> Option<&CheckedCall> {
        self.calls.get(expression)
    }
    /// Returns the exact module graph and source snapshots that were checked.
    #[must_use]
    pub const fn graph(&self) -> &ModuleGraph {
        &self.graph
    }

    /// Returns the complete static-analysis facts for this program.
    #[must_use]
    pub const fn report(&self) -> &FileCheckResult {
        &self.report
    }

    /// Transfers the checked snapshot and its semantic facts to an owning phase.
    #[must_use]
    pub fn into_parts(self) -> (ModuleGraph, FileCheckResult) {
        (self.graph, self.report)
    }
}

/// Invalid analysis output retained for diagnostics and editor-oriented recovery.
///
/// The type deliberately has no conversion into [`CheckedProgram`]. Callers may
/// inspect the report, update their source snapshot, and run checking again.
pub struct InvalidProgram {
    graph: ModuleGraph,
    report: FileCheckResult,
}

impl InvalidProgram {
    /// Returns the module graph whose sources failed static validation.
    #[must_use]
    pub const fn graph(&self) -> &ModuleGraph {
        &self.graph
    }

    /// Returns the recovering report, including every source diagnostic.
    #[must_use]
    pub const fn report(&self) -> &FileCheckResult {
        &self.report
    }

    /// Transfers the invalid snapshot and report to a diagnostic owner.
    #[must_use]
    pub fn into_parts(self) -> (ModuleGraph, FileCheckResult) {
        (self.graph, self.report)
    }
}

/// Checks an owned source snapshot and separates valid compiler input from
/// recovering analysis output.
///
/// File-loading failures use the outer [`FileResult`]. A successfully loaded but
/// invalid program returns [`InvalidProgram`], preserving its diagnostics without
/// granting access to the lowering contract.
///
/// # Errors
///
/// Returns a file error if a source in `graph` cannot be loaded from `world`.
pub fn check_checked_program(
    world: &dyn World,
    graph: ModuleGraph,
) -> FileResult<Result<CheckedProgram, InvalidProgram>> {
    let report = check_program(world, &graph)?;
    if report.is_valid() {
        let calls = calls::CheckedCalls::new(&report);
        Ok(Ok(CheckedProgram {
            graph,
            report,
            calls,
        }))
    } else {
        Ok(Err(InvalidProgram { graph, report }))
    }
}
