//! Source-based checking with ordinary or explicitly declared recovery contracts.
//!
//! Call [`check_fixture`] with the same [`TestWorld`] used by parser and resolver
//! fixtures. Check [`CheckedFixture::reached`] before reading the optional report;
//! recovery contracts may intentionally expose partial semantic information.
use crate::FileCheckResult;
use compose_library::diag::{FileResult, SourceDiagnostic};
use compose_resolve::fixture::{ResolvedFixture, resolve_fixture};
use compose_test_support::{AnalysisContract, Stage, TestWorld};

/// Result of running the source fixture through type checking.
pub struct CheckedFixture {
    /// Parser/resolver result, updated with the checker stage when reached.
    pub frontend: ResolvedFixture,
    /// Partial or complete checker report when checking was attempted.
    pub report: Option<FileCheckResult>,
}
impl CheckedFixture {
    /// Returns the last stage completed under the analysis contract.
    #[must_use]
    pub const fn reached(&self) -> Stage {
        self.frontend.reached
    }
    /// Returns errors from the most recently reached stage.
    #[must_use]
    pub fn errors(&self) -> &[SourceDiagnostic] {
        &self.frontend.errors
    }
}

/// Runs production checking after the fixture satisfies preceding-stage contracts.
///
/// Earlier diagnostics retained by the production checker are filtered from the
/// checker stage snapshot, while genuinely new type errors remain. This lets
/// recovery tests distinguish an accepted upstream failure from a downstream one.
///
/// # Errors
///
/// Returns a file error if a source needed by production checking cannot be loaded.
pub fn check_fixture(world: &TestWorld, contract: &AnalysisContract) -> FileResult<CheckedFixture> {
    let mut frontend = resolve_fixture(world, contract);
    if contract.target <= Stage::Resolve
        || frontend.reached != Stage::Resolve
        || !contract.accepts(Stage::Resolve, &frontend.errors)
    {
        return Ok(CheckedFixture {
            frontend,
            report: None,
        });
    }
    let report = crate::check_program(world, &world.graph)?;
    // The production checker retains frontend errors. They remain in their
    // originating stage, rather than becoming new type errors during recovery.
    frontend.errors = report
        .source_diagnostics()
        .into_iter()
        .filter(|d| {
            !frontend.stages.iter().any(|(_, errors)| {
                errors
                    .iter()
                    .any(|prior| prior.span == d.span && prior.message == d.message)
            })
        })
        .collect();
    for warning in report.messages().warnings() {
        if !frontend.warnings.contains(warning) {
            frontend.warnings.push(warning.clone());
        }
    }
    frontend.reached = Stage::Check;
    frontend
        .stages
        .push((Stage::Check, frontend.errors.clone()));
    Ok(CheckedFixture {
        frontend,
        report: Some(report),
    })
}
