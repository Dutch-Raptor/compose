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

pub struct TestResult {
    pub target: Stage,
    pub reached: Stage,
    pub stages: Vec<(Stage, Vec<SourceDiagnostic>)>,
    pub value: SourceResult<Value>,
    pub warnings: EcoVec<SourceDiagnostic>,
    pub world: TestWorld,
}

impl TestResult {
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

    pub fn errors(&self) -> &[SourceDiagnostic] {
        match &self.value {
            Ok(_) => &[],
            Err(errors) => errors,
        }
    }

    pub fn warnings(&self) -> &[SourceDiagnostic] {
        &self.warnings
    }

    #[track_caller]
    pub fn assert_no_warnings(self) -> Self {
        if !self.warnings.is_empty() {
            print_diagnostics(&self.world, &[], &self.warnings);
            panic!("expected no warnings, but got: {:?}", self.warnings);
        }
        self
    }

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

    pub fn get_value(self) -> Value {
        self.value.expect("code failed to evaluate")
    }

    #[allow(unused)]
    pub fn get_warnings(&self) -> EcoVec<SourceDiagnostic> {
        self.warnings.clone()
    }

    #[allow(unused)]
    pub fn get_errors(&self) -> EcoVec<SourceDiagnostic> {
        match &self.value {
            Ok(_) => eco_vec!(),
            Err(errors) => errors.clone(),
        }
    }

    pub fn assert_stdout(&self, expected: &str) {
        let stdout = self.world.stdout();
        assert_eq!(stdout, expected);
    }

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
pub fn eval_fixture(world: TestWorld) -> TestResult {
    analyse_fixture(world, AnalysisContract::ordinary(Stage::Run))
}

#[must_use]
pub fn analyse_code(code: &str, stage: Stage) -> TestResult {
    analyse_fixture(
        TestWorld::from_body(code),
        AnalysisContract::ordinary(stage),
    )
}

#[must_use]
pub fn eval_code(code: &str) -> TestResult {
    eval_fixture(TestWorld::from_body(code))
}

#[must_use]
pub fn eval_value(code: &str, returns: &str) -> TestResult {
    eval_fixture(
        TestWorld::builder()
            .entrypoint("main.comp", body(code).returns(returns))
            .build()
            .expect("valid fixture"),
    )
}

#[track_caller]
pub fn assert_eval(code: &str) -> Value {
    eval_code(code)
        .assert_no_warnings()
        .assert_no_errors()
        .get_value()
}

#[track_caller]
pub fn assert_eval_value(code: &str, returns: &str) -> Value {
    eval_value(code, returns)
        .assert_no_warnings()
        .assert_no_errors()
        .get_value()
}
