//! Adapter from valid static-analysis output into generic HIR.

use crate::TypeTable;
use compose_typeinfo::TypeParameterId;
use compose_types::{CheckedEvidence, CheckedProgram, DeclaredType, EvidenceSource};
use std::collections::HashSet;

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
    let symbols = &report.source.resolution.symbol_table;
    let mut lowerer = TypeLowerer::new();
    let mut next_owner = 0_u64;

    for signature in report.declarations.signatures.values() {
        let owner = next_owner;
        next_owner += 1;
        lowerer.register_parameters(
            owner,
            signature.type_parameters.iter().map(|parameter| {
                let name = symbols
                    .get(*parameter)
                    .map(|symbol| symbol.metadata().name.to_string())
                    .unwrap_or_else(|| "T".into());
                (*parameter, name)
            }),
        );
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
        .declarations
        .type_templates
        .values()
        .chain(report.declarations.member_types.values())
    {
        register_declared_parameters(&mut lowerer, symbols, next_owner, ty);
        next_owner += 1;
        lowerer.lower_declared(ty)?;
    }
    for implementation in &report.declarations.implementations {
        let mut types = vec![&implementation.target, &implementation.interface];
        for (target, interface, _) in &implementation.bounds {
            types.push(target);
            types.push(interface);
        }
        let mut parameters = Vec::new();
        let mut seen = HashSet::new();
        for ty in &types {
            collect_declared_parameters(ty, &mut seen, &mut parameters);
        }
        lowerer.register_parameters(
            next_owner,
            parameters.into_iter().map(|parameter| {
                let name = symbols
                    .get(parameter)
                    .map(|symbol| symbol.metadata().name.to_string())
                    .unwrap_or_else(|| "T".into());
                (parameter, name)
            }),
        );
        next_owner += 1;
        for ty in types {
            lowerer.lower_declared(ty)?;
        }
    }

    for body in report.expressions.bodies.values() {
        for substitutions in body.instantiations.values() {
            for ty in substitutions.values() {
                lowerer.lower(ty)?;
            }
        }
        for evidence in body.evidence.values().flatten() {
            lower_evidence(&mut lowerer, evidence)?;
        }
        for (target, _, _) in body.coercions.values() {
            lowerer.lower(target)?;
        }
        for ty in body
            .expression_types
            .values()
            .chain(body.binding_types.values())
            .chain(body.captures.values().flatten().map(|capture| &capture.ty))
        {
            lowerer.lower(ty)?;
        }
    }
    Ok(lowerer)
}

fn register_declared_parameters(
    lowerer: &mut TypeLowerer,
    symbols: &compose_resolve::symbol::SymbolTable,
    owner: u64,
    ty: &DeclaredType,
) {
    let mut parameters = Vec::new();
    collect_declared_parameters(ty, &mut HashSet::new(), &mut parameters);
    lowerer.register_parameters(
        owner,
        parameters.into_iter().map(|parameter| {
            let name = symbols
                .get(parameter)
                .map(|symbol| symbol.metadata().name.to_string())
                .unwrap_or_else(|| "T".into());
            (parameter, name)
        }),
    );
}

fn collect_declared_parameters(
    ty: &DeclaredType,
    seen: &mut HashSet<TypeParameterId>,
    output: &mut Vec<TypeParameterId>,
) {
    match ty {
        DeclaredType::Param(parameter) if seen.insert(*parameter) => output.push(*parameter),
        DeclaredType::App(_, arguments) => {
            for argument in arguments {
                collect_declared_parameters(argument, seen, output);
            }
        }
        DeclaredType::Fn(parameters, result) => {
            for parameter in parameters {
                collect_declared_parameters(&parameter.ty, seen, output);
            }
            collect_declared_parameters(result, seen, output);
        }
        DeclaredType::Int
        | DeclaredType::Bool
        | DeclaredType::Str
        | DeclaredType::Unit
        | DeclaredType::Never
        | DeclaredType::Param(_)
        | DeclaredType::Unknown(_) => {}
        DeclaredType::Var(variable) => match *variable {},
    }
}

fn lower_evidence(lowerer: &mut TypeLowerer, evidence: &CheckedEvidence) -> Result<(), TypeError> {
    lowerer.lower(&evidence.target)?;
    lowerer.lower(&evidence.interface)?;
    if let EvidenceSource::Implementation { arguments, .. } = &evidence.source {
        for argument in arguments {
            lower_evidence(lowerer, argument)?;
        }
    }
    Ok(())
}
