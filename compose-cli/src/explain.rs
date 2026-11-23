//! Lookup and presentation of diagnostic-code explanations.
//!
//! Explanations print as Markdown for the terminal, or as one JSON object of
//! HTML fragments that the website builds its explanation views from.

use crate::error::CliError;
use compose_doc::{Config, ErrorHandlingMode};
use compose_error_codes::{ERROR_CODES, ErrorCode};

#[derive(Debug, clap::Parser)]
pub(crate) struct Args {
    /// Diagnostic codes to explain, such as E0004. The JSON format explains
    /// every code when none is named.
    codes: Vec<String>,
    /// Output format.
    #[arg(long, value_enum, default_value_t = Format::Terminal)]
    format: Format,
}

/// How explanations are written.
#[derive(Clone, Copy, Debug, clap::ValueEnum)]
enum Format {
    /// Markdown with colored diagnostics in its examples.
    Terminal,
    /// One JSON object mapping each code to its explanation as an HTML fragment.
    Json,
}

/// Prints the explanations `args` asks for to stdout.
pub(crate) fn run(args: &Args) -> Result<(), CliError> {
    let codes = if args.codes.is_empty() {
        match args.format {
            Format::Terminal => {
                eprintln!("Name a diagnostic code to explain, such as E0004.");
                return Err(CliError::Execution);
            }
            Format::Json => ERROR_CODES.to_vec(),
        }
    } else {
        args.codes
            .iter()
            .map(|code| {
                compose_error_codes::lookup(code).ok_or_else(|| {
                    eprintln!("No error code found for {code}");
                    CliError::Execution
                })
            })
            .collect::<Result<_, _>>()?
    };
    match args.format {
        Format::Terminal => {
            for code in codes {
                println!("{}", render(code, Config::new().with_ansi())?);
            }
        }
        Format::Json => {
            let mut fragments = serde_json::Map::new();
            for code in codes {
                let markdown = render(code, Config::new().with_no_color())?;
                fragments.insert(
                    code.code.to_owned(),
                    compose_doc::markdown_to_html(&markdown).into(),
                );
            }
            println!("{}", serde_json::Value::Object(fragments));
        }
    }
    Ok(())
}

/// Fills in the examples of `code`'s explanation, rendering diagnostics as `config` says.
fn render(code: &ErrorCode, config: Config) -> Result<String, CliError> {
    // Explanations remain useful when their embedded examples lag current analysis.
    let config = config
        .with_output_block_error_mode(ErrorHandlingMode::Ignore)
        .with_code_block_error_mode(ErrorHandlingMode::Ignore);
    compose_doc::transform_markdown(code.description, &config).map_err(|error| {
        eprintln!(
            "Something went wrong while transforming the explanation of {}: {}",
            code.code, error.message
        );
        CliError::Execution
    })
}
