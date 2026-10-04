use crate::block::BlockHeader;
use compose_eval::test::{TestWorld, analyse_fixture, body, module};
use compose_library::diag::SourceDiagnostic;
use compose_test_support::{AnalysisContract, Stage};

#[derive(Clone, Debug)]
pub(crate) struct FixtureDefinition {
    pub entrypoint: String,
    pub text: String,
    pub module: bool,
    pub returns: String,
    pub files: Vec<(String, String)>,
    pub contract: AnalysisContract,
}
impl FixtureDefinition {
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
        let result = analyse_fixture(world, self.contract.clone());
        Ok(EvalResult {
            stdout: result.world.stdout(),
            errors: result.errors().to_vec(),
            warnings: result.warnings().to_vec(),
            reached: result.reached,
            target: result.target,
            world: result.world,
        })
    }
}

#[derive(Debug, Clone)]
pub(crate) struct EvalResult {
    pub world: TestWorld,
    pub stdout: String,
    pub warnings: Vec<SourceDiagnostic>,
    pub errors: Vec<SourceDiagnostic>,
    pub reached: Stage,
    pub target: Stage,
}
