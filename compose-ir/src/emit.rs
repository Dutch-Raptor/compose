//! Adapter from valid static-analysis output into generic HIR.

use crate::TypeTable;
use compose_types::{CheckedEvidence, CheckedProgram, EvidenceSource};

mod hir;
mod types;

pub use hir::{Error, emit};
pub use types::{Error as TypeError, TypeLowerer};

/// Borrowed lowering input whose type proves that static analysis succeeded.
///
/// This adapter intentionally exposes the checked snapshot without inventing
/// fallback semantics. HIR emission is added operation-by-operation once the
/// corresponding normalized semantic facts are exported by static analysis.
pub struct Input<'program> {
    program: &'program CheckedProgram,
}

impl<'program> Input<'program> {
    /// Creates a lowering input from the only accepted compiler seam.
    #[must_use]
    pub const fn new(program: &'program CheckedProgram) -> Self {
        Self { program }
    }

    /// Returns the valid checked program retained by this lowering session.
    #[must_use]
    pub const fn checked_program(&self) -> &'program CheckedProgram {
        self.program
    }
}

/// Lowers every finalized semantic type reachable from checked declarations and
/// body facts into one program-scoped table.
///
/// This is the first pass of HIR emission. It intentionally consumes only
/// semantic output; syntax traversal cannot create or reinterpret types.
///
/// # Errors
///
/// Returns [`TypeError`] when recovery information or an unowned generic binder
/// crosses the valid-program seam.
pub fn type_table(input: &Input<'_>) -> Result<TypeTable, TypeError> {
    Ok(collect_types(input)?.finish())
}

fn collect_types(input: &Input<'_>) -> Result<TypeLowerer, TypeError> {
    let report = input.checked_program().report();
    let symbols = report.source().resolution().symbol_table();
    let mut lowerer = TypeLowerer::new();

    for (parameter, declaration) in report.declarations().binders() {
        let name = symbols
            .get(*parameter)
            .map_or_else(|| "T".into(), |symbol| symbol.metadata().name.clone());
        lowerer.register_binder(*parameter, *declaration, name);
    }

    for signature in report.declarations().signatures().values() {
        for parameter in &signature.parameters {
            lowerer.lower_declared(&parameter.ty)?;
        }
        lowerer.lower_declared(&signature.result)?;
        for (target, interface, _) in &signature.bounds {
            lowerer.lower_declared(target)?;
            lowerer.lower_declared(interface)?;
        }
    }

    for ty in report
        .declarations()
        .type_templates()
        .values()
        .chain(report.declarations().member_types().values())
    {
        lowerer.lower_declared(ty)?;
    }
    for implementation in report.declarations().implementations() {
        let mut types = vec![&implementation.target, &implementation.interface];
        for (target, interface, _) in &implementation.bounds {
            types.push(target);
            types.push(interface);
        }
        for ty in types {
            lowerer.lower_declared(ty)?;
        }
    }

    for body in report.expressions().bodies().values() {
        for substitutions in body.instantiations().values() {
            for ty in substitutions.values() {
                lowerer.lower(ty)?;
            }
        }
        for evidence in body.evidence().values().flatten() {
            lower_evidence(&mut lowerer, evidence)?;
        }
        for conversion in body.coercions().values() {
            lower_evidence(&mut lowerer, conversion.evidence())?;
        }
        for ty in body
            .expression_types()
            .values()
            .chain(body.binding_types().values())
            .chain(
                body.captures()
                    .values()
                    .flatten()
                    .map(|capture| &capture.ty),
            )
        {
            lowerer.lower(ty)?;
        }
    }
    Ok(lowerer)
}

fn lower_evidence(lowerer: &mut TypeLowerer, evidence: &CheckedEvidence) -> Result<(), TypeError> {
    lowerer.lower(&evidence.target)?;
    lowerer.lower(&evidence.interface)?;
    if let EvidenceSource::Implementation {
        arguments,
        type_arguments,
        ..
    } = &evidence.source
    {
        for (_, argument) in type_arguments {
            lowerer.lower(argument)?;
        }
        for argument in arguments {
            lower_evidence(lowerer, argument)?;
        }
    }
    Ok(())
}
