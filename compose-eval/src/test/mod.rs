//! End-to-end fixtures for checking and evaluating authored Compose source.
//!
//! Build a [`TestWorld`] with [`body`] for expression-oriented snippets or
//! [`module`] for complete module source, then call [`eval_fixture`] with an
//! [`AnalysisContract`] that states the expected pipeline stage and recovery
//! behavior. [`TestResult`] provides assertions and authored-coordinate
//! diagnostics.

use crate::Machine;
use compose_error_codes::ErrorCode;
use compose_library::Value;
use compose_library::diag::compose_codespan_reporting::term::termcolor::{
    ColorChoice, StandardStream,
};
use compose_library::diag::{
    SourceDiagnostic, SourceResult, write_diagnostics, write_diagnostics_to_string,
};
use ecow::{EcoVec, eco_vec};

#[cfg(test)]
mod fixtures;
mod flow_variables;
#[cfg(test)]
mod iterators;
#[cfg(test)]
mod module_foundations;
#[cfg(test)]
mod output_callables;
#[cfg(test)]
mod snippets;

pub use compose_test_support::TestWorld;
pub use compose_test_support::{AnalysisContract, Stage, body, module};

/// Renders fixture diagnostics against authored source on standard output.
pub fn print_diagnostics(
    world: &TestWorld,
    errors: &[SourceDiagnostic],
    warnings: &[SourceDiagnostic],
) {
    let stdout = StandardStream::stdout(ColorChoice::Always);
    write_diagnostics(
        &world.authored_world(),
        errors,
        warnings,
        &mut stdout.lock(),
        &Default::default(),
    )
    .expect("failed to print diagnostics");
}

/// Result of analysing or executing a source fixture.
pub struct TestResult {
    /// Stage requested by the caller.
    pub target: Stage,
    /// Last stage completed under the fixture's analysis contract.
    pub reached: Stage,
    /// Authored-coordinate errors captured after each attempted stage.
    pub stages: Vec<(Stage, Vec<SourceDiagnostic>)>,
    /// Runtime value, or errors from the last reached stage.
    pub value: SourceResult<Value>,
    /// Deduplicated warnings accumulated across all reached stages.
    pub warnings: EcoVec<SourceDiagnostic>,
    /// World that owns sources, captured I/O, and diagnostic provenance.
    pub world: TestWorld,
}

impl TestResult {
    /// Asserts that the target stage was reached without errors and returns `self`.
    #[track_caller]
    pub fn assert_no_errors(self) -> Self {
        assert_eq!(
            self.reached,
            self.target,
            "stage contract failed: {:?}",
            self.errors()
        );
        match &self.value {
            Ok(_) => {}
            Err(errors) => {
                print_diagnostics(&self.world, errors, &self.warnings);
                panic!("expected no errors, but got: {:?}", errors)
            }
        }
        self
    }

    /// Returns errors from the last reached stage, if any.
    pub fn errors(&self) -> &[SourceDiagnostic] {
        match &self.value {
            Ok(_) => &[],
            Err(errors) => errors,
        }
    }

    /// Returns warnings accumulated across the reached stages.
    pub fn warnings(&self) -> &[SourceDiagnostic] {
        &self.warnings
    }

    /// Asserts that analysis and execution emitted no warnings and returns `self`.
    #[track_caller]
    pub fn assert_no_warnings(self) -> Self {
        if !self.warnings.is_empty() {
            print_diagnostics(&self.world, &[], &self.warnings);
            panic!("expected no warnings, but got: {:?}", self.warnings);
        }
        self
    }

    /// Asserts an order-independent, exact multiset of diagnostic codes.
    ///
    /// The target stage must have been reached; this prevents an upstream error
    /// from accidentally satisfying a downstream assertion.
    #[track_caller]
    pub fn assert_errors(self, expected_errors: &[&ErrorCode]) -> Self {
        assert_eq!(
            self.reached,
            self.target,
            "an earlier stage failed before the target layer: {:?}",
            self.errors()
        );
        let mut expected: Vec<_> = expected_errors.iter().map(|e| e.code).collect();
        let mut actual: Vec<_> = self
            .errors()
            .iter()
            .map(|d| d.code.map_or("<uncoded>", |c| c.code))
            .collect();
        expected.sort();
        actual.sort();
        assert_eq!(
            actual,
            expected,
            "{}",
            write_diagnostics_to_string(&self.world.authored_world(), self.errors(), &[])
        );

        self
    }

    /// Asserts an order-independent, exact multiset of warning codes.
    #[track_caller]
    pub fn assert_warnings(self, expected_warnings: &[&ErrorCode]) -> Self {
        let mut expected: Vec<_> = expected_warnings.iter().map(|e| e.code).collect();
        let mut actual: Vec<_> = self
            .warnings
            .iter()
            .map(|d| d.code.map_or("<uncoded>", |c| c.code))
            .collect();
        expected.sort();
        actual.sort();
        assert_eq!(
            actual,
            expected,
            "{}",
            write_diagnostics_to_string(&self.world.authored_world(), &[], &self.warnings)
        );

        self
    }

    /// Returns the successful value or panics with the captured diagnostics.
    pub fn get_value(self) -> Value {
        self.value.expect("code failed to evaluate")
    }

    /// Clones all captured warnings.
    #[allow(
        unused,
        reason = "the public fixture assertion surface is consumed selectively by downstream tests"
    )]
    pub fn get_warnings(&self) -> EcoVec<SourceDiagnostic> {
        self.warnings.clone()
    }

    /// Clones all captured errors, returning an empty vector on success.
    #[allow(
        unused,
        reason = "the public fixture assertion surface is consumed selectively by downstream tests"
    )]
    pub fn get_errors(&self) -> EcoVec<SourceDiagnostic> {
        match &self.value {
            Ok(_) => eco_vec!(),
            Err(errors) => errors.clone(),
        }
    }

    /// Asserts the exact UTF-8 text written by the fixture.
    pub fn assert_stdout(&self, expected: &str) {
        let stdout = self.world.stdout();
        assert_eq!(stdout, expected);
    }

    /// Asserts that captured UTF-8 output satisfies `predicate`.
    pub fn assert_stdout_predicate(&self, predicate: impl FnOnce(&str) -> bool) {
        let stdout = self.world.stdout();
        assert!(predicate(&stdout));
    }
}

/// Run the ordinary preceding stages; recovery expectations never permit execution.
pub fn analyse_fixture(world: TestWorld, contract: AnalysisContract) -> TestResult {
    let checked =
        compose_types::fixture::check_fixture(&world, &contract).expect("fixture source exists");
    let mut stages = checked.frontend.stages;
    let mut errors = checked.frontend.errors;
    let mut warnings = checked.frontend.warnings;
    let mut reached = checked.frontend.reached;
    let mut value = Ok(Value::unit());
    if contract.target == Stage::Run
        && reached == Stage::Check
        && contract.accepts(Stage::Check, &errors)
    {
        reached = Stage::Run;
        let mut vm = Machine::new(&world);
        let result = if world.is_body() {
            crate::eval_function(
                &world.graph,
                &mut vm,
                &[compose_test_support::BODY_FUNCTION],
            )
        } else {
            crate::eval_program(&world.graph, &mut vm)
        };
        errors = result
            .value
            .as_ref()
            .err()
            .map_or_else(Vec::new, |e| e.iter().cloned().collect());
        value = result.value;
        warnings.extend(result.warnings);
        stages.push((Stage::Run, errors.clone()));
    }
    if !errors.is_empty() {
        value = Err(errors.into_iter().collect());
    }
    let value = value.map_err(|errors| {
        errors
            .into_iter()
            .map(|d| world.map_diagnostic(d))
            .collect()
    });
    let mut seen = Vec::new();
    warnings.retain(|d| {
        if seen.contains(d) {
            false
        } else {
            seen.push(d.clone());
            true
        }
    });
    let warnings = warnings
        .into_iter()
        .map(|d| world.map_diagnostic(d))
        .collect();
    let stages = stages
        .into_iter()
        .map(|(s, errors)| {
            (
                s,
                errors
                    .into_iter()
                    .map(|d| world.map_diagnostic(d))
                    .collect(),
            )
        })
        .collect();
    TestResult {
        value,
        warnings,
        world,
        target: contract.target,
        reached,
        stages,
    }
}

#[must_use]
/// Executes a fixture under the ordinary no-upstream-errors contract.
pub fn eval_fixture(world: TestWorld) -> TestResult {
    analyse_fixture(world, AnalysisContract::ordinary(Stage::Run))
}

#[must_use]
/// Analyses a Unit-returning body snippet through `stage` without executing it.
pub fn analyse_code(code: &str, stage: Stage) -> TestResult {
    analyse_fixture(
        TestWorld::from_body(code),
        AnalysisContract::ordinary(stage),
    )
}

#[must_use]
/// Executes an independent Unit-returning body snippet.
pub fn eval_code(code: &str) -> TestResult {
    eval_fixture(TestWorld::from_body(code))
}

#[must_use]
/// Executes a body snippet whose generated function declares `returns`.
///
/// The returned [`TestResult`] contains a harness error only if `returns` is not
/// exactly one valid Compose type; language errors in `code` remain diagnostics.
pub fn eval_value(code: &str, returns: &str) -> TestResult {
    eval_fixture(
        TestWorld::builder()
            .entrypoint("main.comp", body(code).returns(returns))
            .build()
            .expect("valid fixture"),
    )
}

#[track_caller]
/// Executes a Unit-returning body and returns its value after asserting success.
pub fn assert_eval(code: &str) -> Value {
    eval_code(code)
        .assert_no_warnings()
        .assert_no_errors()
        .get_value()
}

#[track_caller]
/// Executes a typed body and returns its value after asserting clean success.
pub fn assert_eval_value(code: &str, returns: &str) -> Value {
    eval_value(code, returns)
        .assert_no_warnings()
        .assert_no_errors()
        .get_value()
}
