//! `compose check` and `compose infer` execution and diagnostic presentation.

use crate::{FileArgs, error::CliError, world::SystemWorld};
use compose_library::SourceDiagnostic;
use compose_types::{FileCheckResult, check_program};

/// Both commands share parsing, checking, recovery and diagnostic ordering.
pub(crate) fn check(args: FileArgs, show_types: bool) -> Result<(), CliError> {
    let world = SystemWorld::from_file(&args.file)?;
    let source = world.entry_point_source()?;
    if args.print_ast {
        println!("{:#?}", source.root_node());
    }
    if args.print_tokens {
        crate::inspect::print_tokens(source.text(), source.id());
    }
    let graph = world.module_graph()?;
    let report = check_program(&world, &graph)?;
    crate::print_diagnostics(
        &world,
        &report.source_diagnostics(),
        report.messages().warnings(),
    )?;
    if show_types {
        crate::print_diagnostics(&world, &inferred_type_notes(&report), &[])?;
    }
    if report.is_valid() {
        Ok(())
    } else {
        Err(CliError::Execution)
    }
}

/// Projects inferred expression types into source-ordered informational notes.
fn inferred_type_notes(report: &FileCheckResult) -> Vec<SourceDiagnostic> {
    let mut entries: Vec<_> = report
        .expressions()
        .bodies()
        .values()
        .flat_map(compose_types::TypingResult::expression_types)
        .filter_map(|(id, ty)| {
            report
                .source()
                .expression_ids()
                .get_span(*id)
                .map(|span| (span, ty))
        })
        .collect();
    entries.sort_by_key(|(span, _)| span.range().map(|range| (range.start, range.end)));
    entries
        .into_iter()
        .map(|(span, ty)| {
            SourceDiagnostic::create_note(
                span,
                format!(
                    "type `{}`",
                    ty.display_with_symbols(Some(report.source().resolution().symbol_table()))
                ),
            )
        })
        .collect()
}
