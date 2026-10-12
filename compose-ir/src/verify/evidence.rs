//! Evidence goals are compared after applying each declaration's own substitutions.

use super::{Error, hir};
use crate::{TypeId, TypeKind, TypeTable};

/// A type template interpreted under one declaration's substitution.
#[derive(Clone, Copy)]
struct Applied<'a> {
    ty: TypeId,
    parameters: &'a [TypeId],
    arguments: &'a [TypeId],
}

impl Applied<'_> {
    /// Replaces a binder once; supplied arguments belong to the caller's scope.
    fn resolved(self) -> Self {
        self.parameters
            .iter()
            .position(|parameter| *parameter == self.ty)
            .and_then(|index| self.arguments.get(index))
            .map_or(self, |argument| Self {
                ty: *argument,
                parameters: &[],
                arguments: &[],
            })
    }

    /// Keeps the substitution context while descending into a type constructor.
    const fn child(self, ty: TypeId) -> Self {
        Self { ty, ..self }
    }
}

/// Compares applied templates without interning types or performing inference.
fn equal(types: &TypeTable, left: Applied<'_>, right: Applied<'_>) -> bool {
    let left = left.resolved();
    let right = right.resolved();
    match (types.get(left.ty), types.get(right.ty)) {
        (
            Some(TypeKind::Nominal {
                declaration: a,
                arguments: aa,
                ..
            }),
            Some(TypeKind::Nominal {
                declaration: b,
                arguments: ba,
                ..
            }),
        ) => {
            a == b
                && aa.len() == ba.len()
                && aa
                    .iter()
                    .zip(ba)
                    .all(|(a, b)| equal(types, left.child(*a), right.child(*b)))
        }
        (
            Some(TypeKind::Function {
                parameters: ap,
                result: ar,
            }),
            Some(TypeKind::Function {
                parameters: bp,
                result: br,
            }),
        ) => {
            ap.len() == bp.len()
                && ap.iter().zip(bp).all(|(a, b)| {
                    a.mode == b.mode
                        && a.name == b.name
                        && equal(types, left.child(a.ty), right.child(b.ty))
                })
                && equal(types, left.child(*ar), right.child(*br))
        }
        (Some(a), Some(b)) => a == b,
        _ => false,
    }
}

/// Compares types after independently applying their declaring scopes' substitutions.
pub(super) fn same_type(
    types: &TypeTable,
    left: TypeId,
    left_parameters: &[TypeId],
    left_arguments: &[TypeId],
    right: TypeId,
    right_parameters: &[TypeId],
    right_arguments: &[TypeId],
) -> bool {
    equal(
        types,
        Applied {
            ty: left,
            parameters: left_parameters,
            arguments: left_arguments,
        },
        Applied {
            ty: right,
            parameters: right_parameters,
            arguments: right_arguments,
        },
    )
}

/// Verifies that a witness supplies the required relationship and dispatch capability.
pub(super) fn verify_goal(
    program: &hir::Program,
    function: &hir::Function,
    plan: &hir::EvidencePlan,
    required: &hir::EvidenceRequirement,
    parameters: &[TypeId],
    arguments: &[TypeId],
    path: &str,
) -> Result<(), Error> {
    let (target, interface, concrete, own_parameters, own_arguments): (
        _,
        _,
        _,
        &[TypeId],
        &[TypeId],
    ) = match plan {
        hir::EvidencePlan::Static {
            implementation,
            type_arguments,
            ..
        } => {
            let contract = program
                .implementations
                .get(implementation.index())
                .ok_or_else(|| Error::new(path, "evidence implementation is out of range"))?;
            (
                contract.provides.target,
                contract.provides.interface,
                contract.provides.concrete,
                &contract.type_parameters,
                type_arguments,
            )
        }
        hir::EvidencePlan::Parameter { index, .. } => {
            let contract = function
                .evidence_parameters
                .get(index.index())
                .ok_or_else(|| Error::new(path, "evidence parameter is out of range"))?;
            (
                contract.target,
                contract.interface,
                contract.concrete,
                &[],
                &[],
            )
        }
        hir::EvidencePlan::Dynamic { interface, .. } => (*interface, *interface, false, &[], &[]),
    };
    let actual = |ty| Applied {
        ty,
        parameters: own_parameters,
        arguments: own_arguments,
    };
    let expected = |ty| Applied {
        ty,
        parameters,
        arguments,
    };
    if required.concrete && !concrete {
        return Err(Error::new(
            path,
            "dynamic evidence cannot satisfy a concrete requirement",
        ));
    }
    if !equal(&program.types, actual(target), expected(required.target))
        || !equal(
            &program.types,
            actual(interface),
            expected(required.interface),
        )
    {
        return Err(Error::new(
            path,
            "evidence does not prove the required applied relationship",
        ));
    }
    Ok(())
}
