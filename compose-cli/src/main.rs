/*!
# Welcome to the Compose CLI!

This is the documentation for the Compose CLI.
For the documentation of the Compose language, see [the language docs](compose).
*/
use crate::error::CliError;
use clap::Parser;
use compose_codespan_reporting::term;
use compose_codespan_reporting::term::termcolor::{ColorChoice, StandardStream};
use compose_library::World;
use compose_library::diag::{SourceDiagnostic, write_diagnostics};
use compose_resolve::{ExprIdTable, NameResolver};
use std::path::PathBuf;

mod check;
mod error;
mod explain;
mod format;
mod highlight;
mod inspect;
mod lsp;
mod world;

use crate::world::SystemWorld;
use compose_utils::ENABLE_TRACE;

#[derive(Debug, clap::Parser)]
#[command(version)]
struct Args {
    #[clap(subcommand)]
    command: Command,

    /// Enable internal tracing output.
    #[clap(long)]
    trace: bool,
}

#[derive(Debug, clap::Subcommand)]
enum Command {
    /// Format Compose source without resolving modules or checking types.
    Fmt(format::Args),
    /// Explain a diagnostic code.
    Explain(ExplainArgs),
    /// Resolve names in one source file without checking types.
    Resolve(FileArgs),
    /// Check a program and print every inferred expression type.
    Infer(FileArgs),
    /// Check an executable and its complete declared module tree without running it.
    Check(FileArgs),
    /// Serve the language server over stdin and stdout.
    Lsp,
    /// Render syntax-highlighted source as HTML or JSON.
    Highlight(highlight::Args),
}

#[derive(Debug, clap::Parser)]
struct FileArgs {
    /// Entry source file.
    file: PathBuf,

    #[clap(long)]
    /// Print the concrete syntax tree before analysis.
    print_ast: bool,

    /// Print lexer tokens before analysis.
    #[clap(long)]
    print_tokens: bool,
}

#[derive(Debug, clap::Parser)]
struct ExplainArgs {
    /// Diagnostic code to explain.
    code: String,
}

fn main() -> std::process::ExitCode {
    match run() {
        Ok(()) => std::process::ExitCode::SUCCESS,
        Err(CliError::Execution) => std::process::ExitCode::FAILURE,
        Err(error) => {
            eprintln!("{error}");
            std::process::ExitCode::FAILURE
        }
    }
}

fn run() -> Result<(), CliError> {
    let args = Args::parse();

    ENABLE_TRACE.store(args.trace, std::sync::atomic::Ordering::Relaxed);

    match args.command {
        Command::Fmt(args) => format::run(args)?,
        Command::Explain(args) => explain::explain_command(args)?,
        Command::Resolve(args) => {
            let file = args.file;
            let world = SystemWorld::from_file(file)?;
            let source = world.entry_point_source()?;

            if args.print_tokens {
                inspect::print_tokens(source.text(), source.id());
            }

            if args.print_ast {
                println!("{:#?}", source.root_node());
            }

            let mut expr_ids = ExprIdTable::new();
            expr_ids.visit_node(source.root_node());

            let name_resolver = NameResolver::new(&expr_ids, &world);
            let resolution = name_resolver.resolve();
            inspect::print_resolution(&world, &expr_ids, &resolution)?;
        }
        Command::Lsp => lsp::serve()?,
        Command::Highlight(args) => highlight::run(&args)?,
        Command::Infer(args) => check::check(args, true)?,
        Command::Check(args) => check::check(args, false)?,
    }
    Ok(())
}

fn print_diagnostics(
    world: &dyn World,
    errors: &[SourceDiagnostic],
    warnings: &[SourceDiagnostic],
) -> Result<(), compose_codespan_reporting::files::Error> {
    let writer = StandardStream::stderr(ColorChoice::Always);
    let config = term::Config::default();

    write_diagnostics(world, errors, warnings, &mut writer.lock(), &config)?;

    Ok(())
}
