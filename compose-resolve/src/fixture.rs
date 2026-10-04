//! Source-based resolution with explicit preceding-stage expectations.
use crate::{ExprIdTable, NameResolver, ResolutionResult};
use compose_library::diag::SourceDiagnostic;
use compose_test_support::{AnalysisContract, Stage, TestWorld};

/// Reports retain canonical spans and IDs; use the world's source map for assertions.
pub struct ResolvedFixture {
    pub reached: Stage,
    pub stages: Vec<(Stage, Vec<SourceDiagnostic>)>,
    pub errors: Vec<SourceDiagnostic>,
    pub warnings: Vec<SourceDiagnostic>,
    pub expression_ids: ExprIdTable,
    pub report: Option<ResolutionResult>,
}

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
    for module in &world.graph.modules {
        result.expression_ids.visit_node(module.source.root_node());
    }
    let mut resolver = NameResolver::new(&result.expression_ids, world);
    resolver.set_emit_diagnostics(false);
    let report = resolver.resolve_program(&world.graph);
    result.errors = report.sink.errors.iter().cloned().collect();
    for unresolved in &report.unresolved_symbols {
        if let Some(span) = result.expression_ids.get_span(unresolved.expr_id) {
            let mut diagnostic =
                SourceDiagnostic::error(span, format!("unresolved symbol `{}`", unresolved.name));
            diagnostic.code = Some(&compose_error_codes::E0011_UNBOUND_VARIABLE);
            result.errors.push(diagnostic);
        }
    }
    result.warnings.extend(report.sink.warnings.iter().cloned());
    result.reached = Stage::Resolve;
    result.stages.push((Stage::Resolve, result.errors.clone()));
    result.report = Some(report);
    result
}
