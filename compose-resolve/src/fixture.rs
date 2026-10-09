//! Source-based resolution with explicit preceding-stage expectations.
//!
//! Call [`crate::fixture::resolve_fixture`] with a shared
//! [`compose_test_support::TestWorld`] and an
//! [`compose_test_support::AnalysisContract`]. Inspect `ResolvedFixture::reached`
//! before using its partial report, especially in parser- or resolver-recovery tests.
use crate::{ExprIdTable, NameResolver, ResolutionResult};
use compose_library::diag::SourceDiagnostic;
use compose_test_support::{AnalysisContract, Stage, TestWorld};

/// Reports retain canonical spans and IDs; use the world's source map for assertions.
pub struct ResolvedFixture {
    /// Last pipeline stage that completed under the supplied contract.
    pub reached: Stage,
    /// Error snapshot produced by each stage that was attempted.
    pub stages: Vec<(Stage, Vec<SourceDiagnostic>)>,
    /// Errors produced by the most recently reached stage.
    pub errors: Vec<SourceDiagnostic>,
    /// Accumulated parser and resolver warnings.
    pub warnings: Vec<SourceDiagnostic>,
    /// Stable expression identities shared with the resolution report.
    pub expression_ids: ExprIdTable,
    /// Partial or complete resolver output when resolution was attempted.
    pub report: Option<ResolutionResult>,
}

/// Runs parsing and, when allowed by `contract`, production name resolution.
///
/// The function stops before resolution when parse diagnostics do not exactly
/// satisfy the contract. Resolution still returns its partial report for explicit
/// recovery tests. Unresolved-symbol records are materialized as `E0011`
/// diagnostics so every failure participates in the same stage contract.
///
/// # Panics
///
/// Panics if an execution contract attempts to permit upstream recovery.
#[must_use]
pub fn resolve_fixture(world: &TestWorld, contract: &AnalysisContract) -> ResolvedFixture {
    assert!(
        contract.target != Stage::Run || contract.upstream.is_empty(),
        "recovery cannot permit execution"
    );
    let errors = world.syntax_errors();
    let warnings = world.syntax_warnings();
    let mut result = ResolvedFixture {
        reached: Stage::Parse,
        stages: vec![(Stage::Parse, errors.clone())],
        errors,
        warnings,
        expression_ids: ExprIdTable::new(),
        report: None,
    };
    if contract.target == Stage::Parse || !contract.accepts(Stage::Parse, &result.errors) {
        return result;
    }
    for (_, module) in world.graph.modules() {
        result.expression_ids.visit_node(module.source.root_node());
    }
    let mut resolver = NameResolver::new(&result.expression_ids, world);
    resolver.set_emit_diagnostics(false);
    let report = resolver.resolve_program(&world.graph);
    result.errors = report.sink.errors().to_vec();
    for unresolved in &report.unresolved_symbols {
        if let Some(span) = result.expression_ids.get_span(unresolved.expr_id) {
            let mut diagnostic =
                SourceDiagnostic::error(span, format!("unresolved symbol `{}`", unresolved.name));
            diagnostic.code = Some(&compose_error_codes::E0011_UNBOUND_VARIABLE);
            result.errors.push(diagnostic);
        }
    }
    result
        .warnings
        .extend(report.sink.warnings().iter().cloned());
    result.reached = Stage::Resolve;
    result.stages.push((Stage::Resolve, result.errors.clone()));
    result.report = Some(report);
    result
}
