use compose_doc::{Config, ErrorHandlingMode};
use compose_error_codes::ERROR_CODES;
use std::fmt::Write;
use std::fs;
use std::path::Path;

fn main() -> Result<(), String> {
    let mut doctests = String::new();
    let out_dir = std::env::var("OUT_DIR").expect("OUT_DIR is always set during builds");
    for code in ERROR_CODES {
        let converted_md = compose_doc::transform_markdown(
            code.description,
            &Config::new()
                .with_no_color()
                .with_code_block_error_mode(ErrorHandlingMode::EmitAsTests)
                .with_output_block_error_mode(ErrorHandlingMode::EmitAsTests),
        )
        .map_err(|e| {
            format!(
                "failed to convert markdown for {} at {}: {}",
                code.name, e.line, e.message
            )
        })?;

        let ty_name = format!(
            "DOC_{}_{}",
            code.code,
            code.name.replace(' ', "_").to_uppercase()
        );

        write!(
            doctests,
            r#"
/**
{converted_md}
*/
#[allow(
    non_snake_case,
    dead_code,
    reason = "the generated documentation module preserves the published diagnostic-code title"
)]
pub mod {ty_name} {{}}


        "#
        )
        .expect("writing to a string is infallible");
    }
    let fixture_docs = include_str!("fixtures/snippets.md");
    let rendered = compose_doc::transform_markdown(fixture_docs, &Config::new().with_no_color())
        .map_err(|error| format!("failed to render fixture contracts: {error:?}"))?;
    if !rendered.contains("Execution pending: typed-IR runtime is not yet available.") {
        return Err("fixture contracts did not retain the pending-execution marker".into());
    }
    let generated = compose_doc::transform_markdown(
        fixture_docs,
        &Config::new()
            .with_no_color()
            .with_code_block_error_mode(ErrorHandlingMode::EmitAsTests)
            .with_output_block_error_mode(ErrorHandlingMode::EmitAsTests),
    )
    .map_err(|error| format!("failed to generate fixture contracts: {error:?}"))?;
    write!(
        doctests,
        "\n/**\n{generated}\n*/\npub mod snippet_fixtures {{}}\n"
    )
    .expect("writing to a string is infallible");
    fs::write(Path::new(&out_dir).join("Error_Codes"), doctests)
        .map_err(|error| format!("failed to write generated documentation tests: {error}"))?;
    Ok(())
}
