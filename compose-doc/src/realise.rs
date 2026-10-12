//! Execution and rendering of one parsed Compose documentation block.

use crate::block::BlockHeader;
use compose_library::diag::SourceDiagnostic;
use compose_test_support::{AnalysisContract, Stage, TestWorld, body, module};

#[derive(Clone, Debug)]
/// Complete fixture definition shared by eager rendering and generated doctests.
pub(crate) struct FixtureDefinition {
    pub entrypoint: String,
    pub text: String,
    pub module: bool,
    pub returns: String,
    pub files: Vec<(String, String)>,
    pub contract: AnalysisContract,
}
impl FixtureDefinition {
    /// Creates a definition from one entry fence and its validated metadata.
    pub(crate) fn new(text: &str, meta: &BlockHeader) -> Self {
        Self {
            entrypoint: meta
                .entrypoint
                .clone()
                .unwrap_or_else(|| "main.comp".into()),
            text: text.into(),
            module: meta.module,
            returns: meta.returns.clone().unwrap_or_else(|| "()".into()),
            files: vec![],
            contract: meta.contract.clone(),
        }
    }
    /// Runs the fixture to its requested analysis stage and captures diagnostics.
    ///
    /// Builder/configuration failures are returned separately from Compose
    /// diagnostics, which remain inside [`EvalResult`].
    pub(crate) fn evaluate(&self) -> Result<EvalResult, String> {
        let source = if self.module {
            module(&self.text)
        } else {
            body(&self.text).returns(&self.returns)
        };
        let mut builder = TestWorld::builder().entrypoint(&self.entrypoint, source);
        for (path, text) in &self.files {
            builder = builder.file(path, text);
        }
        let world = builder.build().map_err(|e| e.to_string())?;
        let result = compose_types::fixture::check_fixture(&world, &self.contract)
            .map_err(|error| error.to_string())?;
        let pending_execution = self.contract.target == Stage::Run;
        let errors = result
            .errors()
            .iter()
            .cloned()
            .map(|diagnostic| world.map_diagnostic(diagnostic))
            .collect();
        let warnings = result
            .frontend
            .warnings
            .iter()
            .cloned()
            .map(|diagnostic| world.map_diagnostic(diagnostic))
            .collect();
        Ok(EvalResult {
            stdout: if pending_execution {
                "Execution pending: typed-IR runtime is not yet available.\n".into()
            } else {
                String::new()
            },
            errors,
            warnings,
            reached: result.reached(),
            target: self.contract.target,
            pending_execution,
            world,
        })
    }
}

#[derive(Debug, Clone)]
/// Evaluation data consumed by Markdown validation and rendering.
pub(crate) struct EvalResult {
    pub world: TestWorld,
    pub stdout: String,
    pub warnings: Vec<SourceDiagnostic>,
    pub errors: Vec<SourceDiagnostic>,
    pub reached: Stage,
    pub target: Stage,
    /// Whether the authored fence requested the temporarily unavailable runtime.
    pub pending_execution: bool,
}
