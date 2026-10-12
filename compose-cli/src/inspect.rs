//! Human-readable syntax and resolution inspection for static CLI commands.

use compose_library::{SourceDiagnostic, World};
use compose_resolve::{ExprIdTable, ResolutionResult};
use compose_syntax::{FileId, Label, Lexer, Span, SyntaxKind};

/// Prints every non-terminal lexer token for `input` using authored file spans.
pub(crate) fn print_tokens(input: &str, file_id: FileId) {
    let mut lexer = Lexer::new(input, file_id);
    let mut tokens = Vec::new();
    loop {
        match lexer.next() {
            (SyntaxKind::End, _) => break,
            (_, node) => tokens.push(node),
        }
    }

    println!("Tokens: {tokens:#?}\n");
}

/// Prints unresolved names, resolver diagnostics, and the resolved symbol graph.
pub(crate) fn print_resolution(
    world: &dyn World,
    expression_ids: &ExprIdTable,
    resolution: &ResolutionResult,
) -> Result<(), compose_codespan_reporting::files::Error> {
    for unresolved in resolution.unresolved_symbols() {
        let span = expression_ids
            .get_span(unresolved.expr_id)
            .expect("resolved expression must retain its source span");
        let diagnostic =
            SourceDiagnostic::error(span, format!("unresolved symbol `{}`", unresolved.name));
        crate::print_diagnostics(world, &[diagnostic], &[])?;
    }

    crate::print_diagnostics(
        world,
        resolution.sink().errors(),
        resolution.sink().warnings(),
    )?;

    let mut symbols = resolution.symbol_table().iter().collect::<Vec<_>>();
    symbols.sort_by_key(|(id, _)| *id);
    for (id, symbol) in symbols {
        let usages = resolution
            .usages()
            .iter()
            .filter(|usage| usage.symbol_id == *id)
            .collect::<Vec<_>>();
        if matches!(
            symbol.symbol_origin,
            compose_resolve::symbol::SymbolOrigin::Implicit
        ) && usages.is_empty()
        {
            continue;
        }

        let span = symbol
            .symbol_origin
            .expr_id()
            .and_then(|expression| expression_ids.get_span(expression))
            .unwrap_or(Span::detached());
        let mut diagnostic = SourceDiagnostic::create_note(
            span,
            format!(
                "{id:?}: `{}`, kind: {:?}",
                symbol.name, symbol.symbol_origin
            ),
        )
        .with_label_message("defined here");
        diagnostic.labels.extend(usages.iter().map(|usage| {
            Label::secondary(
                expression_ids
                    .get_span(usage.expr_id)
                    .expect("resolved usage must retain its source span"),
                "usage",
            )
        }));
        crate::print_diagnostics(world, &[diagnostic], &[])?;
    }
    Ok(())
}
