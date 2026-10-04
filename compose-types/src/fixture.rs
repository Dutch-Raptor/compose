//! Source-based checking with ordinary or explicitly declared recovery contracts.
use crate::FileCheckResult;
use compose_library::diag::{FileResult, SourceDiagnostic};
use compose_resolve::fixture::{ResolvedFixture, resolve_fixture};
use compose_test_support::{AnalysisContract, Stage, TestWorld};

pub struct CheckedFixture {
    pub frontend: ResolvedFixture,
    pub report: Option<FileCheckResult>,
}
impl CheckedFixture {
    pub fn reached(&self) -> Stage {
        self.frontend.reached
    }
    pub fn errors(&self) -> &[SourceDiagnostic] {
        &self.frontend.errors
    }
}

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
    for warning in &report.warnings {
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
