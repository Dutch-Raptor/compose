//! Interface lookup and method-route contracts for persistent HIR.

use super::{
    Error, evidence, hir, require_substituted_type, type_exists, verify_binder_uses,
    verify_requirement,
};
use crate::{InterfaceMethodSlot, TypeId, TypeKind};

/// Finds the declaration for an applied interface and validates its application arity.
pub(super) fn interface<'a>(
    program: &'a hir::Program,
    ty: TypeId,
    path: &str,
) -> Result<&'a hir::InterfaceDeclaration, Error> {
    let Some(TypeKind::Nominal {
        declaration,
        arguments,
        ..
    }) = program.types.get(ty)
    else {
        return Err(Error::new(path, "witness interface is not nominal"));
    };
    let contract = program.interfaces.iter().find(|contract| matches!(program.types.get(contract.ty), Some(TypeKind::Nominal { declaration: candidate, .. }) if candidate == declaration))
        .ok_or_else(|| Error::new(path, "witness interface has no declaration"))?;
    if arguments.len() != contract.type_parameters.len() {
        return Err(Error::new(
            path,
            "interface application arity differs from its declaration",
        ));
    }
    Ok(contract)
}

/// Joins an applied interface to its complete method contract.
pub(super) fn method<'a>(
    program: &'a hir::Program,
    ty: TypeId,
    slot: InterfaceMethodSlot,
    path: &str,
) -> Result<&'a hir::InterfaceMethod, Error> {
    interface(program, ty, path)?
        .callables
        .get(slot.index())
        .ok_or_else(|| Error::new(path, "interface method slot is out of range"))
}

/// Verifies interface declarations and implementation method routes together.
pub(super) fn catalogs(program: &hir::Program) -> Result<(), Error> {
    let mut declarations = std::collections::HashSet::new();
    for (index, contract) in program.interfaces.iter().enumerate() {
        let path = format!("hir.interface[{index}]");
        let Some(TypeKind::Nominal {
            declaration,
            arguments,
            ..
        }) = program.types.get(contract.ty)
        else {
            return Err(Error::new(&path, "interface declaration is not nominal"));
        };
        if !declarations.insert(*declaration) || arguments != &contract.type_parameters {
            return Err(Error::new(
                &path,
                "interface declaration identity or binders are inconsistent",
            ));
        }
        verify_binder_uses(&program.types, &contract.type_parameters, &path)?;
        verify_methods(program, contract, &path)?;
    }
    for (index, implementation) in program.implementations.iter().enumerate() {
        verify_implementation(
            program,
            implementation,
            &format!("hir.implementation[{index}]"),
        )?;
    }
    Ok(())
}

/// Verifies complete method contracts and their one-to-one dynamic slot projection.
fn verify_methods(
    program: &hir::Program,
    contract: &hir::InterfaceDeclaration,
    path: &str,
) -> Result<(), Error> {
    let mut names = std::collections::HashSet::new();
    let mut slots = std::collections::HashSet::new();
    for method in &contract.callables {
        if !names.insert(&method.name) {
            return Err(Error::new(path, "interface method name is duplicated"));
        }
        if !matches!(
            program.types.get(method.signature),
            Some(TypeKind::Function { .. })
        ) {
            return Err(Error::new(path, "interface method is not callable"));
        }
        verify_binder_uses(&program.types, &method.type_parameters, path)?;
        for requirement in &method.evidence_parameters {
            verify_requirement(&program.types, requirement, path)?;
        }
        let witness = method
            .evidence_parameters
            .get(method.witness.index())
            .ok_or_else(|| Error::new(path, "interface receiver witness slot is out of range"))?;
        if !method.type_parameters.contains(&witness.target) || witness.interface != contract.ty {
            return Err(Error::new(
                path,
                "interface receiver witness differs from its declaration",
            ));
        }
        if let Some(slot) = method.vtable_slot {
            let erased = contract
                .methods
                .get(slot.index())
                .ok_or_else(|| Error::new(path, "interface dynamic slot is out of range"))?;
            if !slots.insert(slot) || witness.concrete {
                return Err(Error::new(
                    path,
                    "interface dynamic slot has an inconsistent witness",
                ));
            }
            require_substituted_type(
                &program.types,
                *erased,
                method.signature,
                &[witness.target],
                &[contract.ty],
                path,
                "erased interface signature",
            )?;
        }
        if let Some(default) = method.default {
            let body = program
                .functions
                .get(default.index())
                .ok_or_else(|| Error::new(path, "interface default body is out of range"))?;
            verify_signature(
                program,
                method,
                &method.type_parameters,
                body,
                &body.type_parameters,
                &(0..body.parameters.len())
                    .map(crate::FunctionParameterSlot::from_index)
                    .collect::<Vec<_>>(),
                path,
            )?;
            if body.evidence_parameters.len() != method.evidence_parameters.len() {
                return Err(Error::new(
                    path,
                    "default body witness count differs from its method",
                ));
            }
            for (index, (actual, required)) in body
                .evidence_parameters
                .iter()
                .zip(&method.evidence_parameters)
                .enumerate()
            {
                if actual.target != required.target
                    || actual.interface != required.interface
                    || actual.concrete != (index == method.witness.index() || required.concrete)
                {
                    return Err(Error::new(
                        path,
                        "default body witness contract differs from its method",
                    ));
                }
            }
        }
    }
    if slots.len() != contract.methods.len() {
        return Err(Error::new(
            path,
            "interface dynamic slots do not cover its declared surface",
        ));
    }
    Ok(())
}

/// Applies a method's interface and receiver binders to one implementation template.
fn method_arguments(
    program: &hir::Program,
    contract: &hir::InterfaceDeclaration,
    method: &hir::InterfaceMethod,
    implementation: &hir::Implementation,
) -> Vec<TypeId> {
    let Some(TypeKind::Nominal { arguments, .. }) =
        program.types.get(implementation.provides.interface)
    else {
        unreachable!("validated interface application")
    };
    let receiver = method.evidence_parameters[method.witness.index()].target;
    method
        .type_parameters
        .iter()
        .map(|parameter| {
            if *parameter == receiver {
                implementation.provides.target
            } else if let Some(index) = contract
                .type_parameters
                .iter()
                .position(|binder| binder == parameter)
            {
                arguments[index]
            } else {
                *parameter
            }
        })
        .collect()
}

/// Verifies the implementation template and every selected body route.
fn verify_implementation(
    program: &hir::Program,
    implementation: &hir::Implementation,
    path: &str,
) -> Result<(), Error> {
    verify_binder_uses(&program.types, &implementation.type_parameters, path)?;
    verify_requirement(&program.types, &implementation.provides, path)?;
    for requirement in &implementation.requirements {
        verify_requirement(&program.types, requirement, path)?;
    }
    let contract = interface(program, implementation.provides.interface, path)?;
    if implementation.methods.len() != contract.callables.len() {
        return Err(Error::new(
            path,
            "implementation method count differs from its interface",
        ));
    }
    for (body, method) in implementation.methods.iter().zip(&contract.callables) {
        verify_method_body(program, implementation, contract, method, body, path)?;
    }
    Ok(())
}

/// Verifies one source, default, or native body route against its method contract.
fn verify_method_body(
    program: &hir::Program,
    implementation: &hir::Implementation,
    contract: &hir::InterfaceDeclaration,
    method: &hir::InterfaceMethod,
    body: &hir::MethodBody,
    path: &str,
) -> Result<(), Error> {
    match body {
        hir::MethodBody::Function {
            function,
            type_arguments,
            evidence_arguments,
            argument_slots,
        } => {
            let body = program
                .functions
                .get(function.index())
                .ok_or_else(|| Error::new(path, "implementation method body is out of range"))?;
            for argument in type_arguments {
                type_exists(&program.types, *argument, path)?;
            }
            let arguments = method_arguments(program, contract, method, implementation);
            verify_signature(
                program,
                method,
                &arguments,
                body,
                type_arguments,
                argument_slots,
                path,
            )?;
            if evidence_arguments.len() != body.evidence_parameters.len() {
                return Err(Error::new(
                    path,
                    "method body witness argument count differs from its declaration",
                ));
            }
            for (source, required) in evidence_arguments.iter().zip(&body.evidence_parameters) {
                let (supplied, parameters, substitutions): (_, &[TypeId], &[TypeId]) = match source
                {
                    hir::MethodEvidenceSource::Implementation(index) => (
                        implementation
                            .requirements
                            .get(index.index())
                            .ok_or_else(|| {
                                Error::new(
                                    path,
                                    "method implementation witness slot is out of range",
                                )
                            })?,
                        &[],
                        &[],
                    ),
                    hir::MethodEvidenceSource::Call(index) => (
                        method
                            .evidence_parameters
                            .get(index.index())
                            .ok_or_else(|| {
                                Error::new(path, "method call witness slot is out of range")
                            })?,
                        &method.type_parameters,
                        &arguments,
                    ),
                };
                if (required.concrete && !supplied.concrete)
                    || !evidence::same_type(
                        &program.types,
                        required.target,
                        &body.type_parameters,
                        type_arguments,
                        supplied.target,
                        parameters,
                        substitutions,
                    )
                    || !evidence::same_type(
                        &program.types,
                        required.interface,
                        &body.type_parameters,
                        type_arguments,
                        supplied.interface,
                        parameters,
                        substitutions,
                    )
                {
                    return Err(Error::new(
                        path,
                        "method body witness route does not prove its requirement",
                    ));
                }
            }
        }
        hir::MethodBody::Default if method.default.is_none() => {
            return Err(Error::new(
                path,
                "implementation selects an absent default body",
            ));
        }
        hir::MethodBody::Default | hir::MethodBody::Native => {}
    }
    Ok(())
}

/// Verifies body substitutions and the permutation from interface slots to body slots.
fn verify_signature(
    program: &hir::Program,
    method: &hir::InterfaceMethod,
    method_arguments: &[TypeId],
    body: &hir::Function,
    body_arguments: &[TypeId],
    slots: &[crate::FunctionParameterSlot],
    path: &str,
) -> Result<(), Error> {
    let Some(TypeKind::Function { parameters, result }) = program.types.get(method.signature)
    else {
        unreachable!("validated method signature")
    };
    if body.type_parameters.len() != body_arguments.len()
        || body.parameters.len() != parameters.len()
        || slots.len() != parameters.len()
    {
        return Err(Error::new(
            path,
            "method body binder or parameter count differs from its contract",
        ));
    }
    let mut selected = std::collections::HashSet::new();
    for (index, (actual, slot)) in body.parameters.iter().zip(slots).enumerate() {
        let expected = parameters
            .get(slot.index())
            .ok_or_else(|| Error::new(path, "method argument slot is out of range"))?;
        if !selected.insert(*slot)
            || actual.mode != expected.mode
            || (actual.mode != crate::ParameterMode::OptionalNamed && slot.index() != index)
            || (actual.mode == crate::ParameterMode::OptionalNamed && actual.name != expected.name)
            || !evidence::same_type(
                &program.types,
                actual.ty,
                &body.type_parameters,
                body_arguments,
                expected.ty,
                &method.type_parameters,
                method_arguments,
            )
        {
            return Err(Error::new(
                path,
                "method body argument route differs from its contract",
            ));
        }
    }
    if !evidence::same_type(
        &program.types,
        body.result,
        &body.type_parameters,
        body_arguments,
        *result,
        &method.type_parameters,
        method_arguments,
    ) {
        return Err(Error::new(
            path,
            "method body result differs from its contract",
        ));
    }
    Ok(())
}
