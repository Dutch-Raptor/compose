//! Portable method contracts and implementation-body routes selected by checking.

use super::{CallableIds, Error, TypeLowerer, emit_bounds, hir};
use crate::{EvidenceParameterSlot, ImplementationId, VtableSlot};
use compose_typeinfo::{FunctionId, TypeName};
use compose_types::{DeclaredType, FileCheckResult, InterfaceLayout};
use ecow::EcoVec;

/// Emits interfaces with both their dynamic surface and complete callable contracts.
pub(super) fn interfaces(
    report: &FileCheckResult,
    callables: &CallableIds,
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::InterfaceDeclaration>, Error> {
    let mut interfaces: EcoVec<_> = report
        .declarations()
        .interfaces()
        .iter()
        .map(|(name, layout)| interface(report, callables, types, name, layout))
        .collect::<Result<_, _>>()?;
    interfaces.make_mut().sort_by_key(|interface| interface.ty);
    Ok(interfaces)
}

/// Emits one interface's erased slots and generic method-selection contracts.
fn interface(
    report: &FileCheckResult,
    callables: &CallableIds,
    types: &mut TypeLowerer,
    name: &TypeName,
    layout: &InterfaceLayout,
) -> Result<hir::InterfaceDeclaration, Error> {
    let application = DeclaredType::App(
        name.clone(),
        layout
            .parameters
            .iter()
            .copied()
            .map(DeclaredType::Param)
            .collect(),
    );
    let methods = layout
        .dynamic_methods
        .iter()
        .map(|method| {
            let signature = report
                .function(*method)
                .expect("interface signature")
                .signature;
            let mut parameters = signature.parameters.clone();
            parameters.first_mut().expect("dynamic receiver").ty = application.clone();
            types.lower_declared(&DeclaredType::Fn(
                parameters,
                Box::new(signature.result.clone()),
            ))
        })
        .collect::<Result<_, _>>()?;
    let contracts = layout.methods.iter().map(|method| {
        let signature = report.function(*method).expect("interface signature").signature;
        let member = report.declarations().declared_members().iter().find(|member| member.symbol == *method).expect("interface member");
        let witness = signature.bounds.iter().position(|(target, interface, _)| {
            matches!(target, DeclaredType::Param(parameter) if Some(*parameter) == layout.self_parameter)
                && matches!(interface, DeclaredType::App(identity, _) if identity == name)
        }).expect("interface receiver requirement");
        Ok(hir::InterfaceMethod {
            name: member.name.clone().into(),
            signature: types.lower_declared(&DeclaredType::Fn(signature.parameters.clone(), Box::new(signature.result.clone())))?,
            type_parameters: signature.type_parameters.iter().map(|parameter| types.parameter(*parameter).expect("registered callable binder")).collect(),
            evidence_parameters: emit_bounds(&signature.bounds, types)?,
            witness: EvidenceParameterSlot::from_index(witness),
            vtable_slot: layout.dynamic_methods.iter().position(|candidate| candidate == method).map(VtableSlot::from_index),
            default: callables.functions.get(method).copied(),
        })
    }).collect::<Result<_, Error>>()?;
    Ok(hir::InterfaceDeclaration {
        ty: types.lower_declared(&application)?,
        type_parameters: layout
            .parameters
            .iter()
            .map(|parameter| types.parameter(*parameter).expect("interface binder"))
            .collect(),
        methods,
        callables: contracts,
    })
}

/// Retains implementation relationships and their checked override/default/native routes.
pub(super) fn implementations(
    report: &FileCheckResult,
    callables: &CallableIds,
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::Implementation>, Error> {
    report
        .declarations()
        .implementations()
        .iter()
        .enumerate()
        .map(|(index, implementation)| {
            let id = ImplementationId::from_index(index);
            let DeclaredType::App(name, _) = &implementation.interface else {
                unreachable!("checked interface application")
            };
            let layout = &report.declarations().interfaces()[name];
            let native = !report
                .declarations()
                .implementation_sources()
                .values()
                .any(|candidate| *candidate == id);
            let methods = layout
                .methods
                .iter()
                .map(|method| {
                    let member = report
                        .declarations()
                        .declared_members()
                        .iter()
                        .find(|member| member.symbol == *method)
                        .expect("interface member");
                    if let Some(function) = report
                        .declarations()
                        .implementation_members()
                        .get(&(id, member.name.clone()))
                    {
                        source_override(report, callables, types, id, layout, *method, *function)
                    } else if native {
                        Ok(hir::MethodBody::Native)
                    } else {
                        assert!(
                            callables.functions.contains_key(method),
                            "checked source implementation requires a default or override"
                        );
                        Ok(hir::MethodBody::Default)
                    }
                })
                .collect::<Result<_, Error>>()?;
            Ok(hir::Implementation {
                type_parameters: super::evidence::implementation_parameters(report, id)
                    .into_iter()
                    .map(|parameter| types.parameter(parameter).expect("implementation binder"))
                    .collect(),
                provides: hir::EvidenceRequirement {
                    target: types.lower_declared(&implementation.target)?,
                    interface: types.lower_declared(&implementation.interface)?,
                    concrete: true,
                },
                requirements: emit_bounds(&implementation.bounds, types)?,
                methods,
            })
        })
        .collect()
}

/// Retains a source override's binder substitutions and witness forwarding slots.
fn source_override(
    report: &FileCheckResult,
    callables: &CallableIds,
    types: &mut TypeLowerer,
    implementation_id: ImplementationId,
    layout: &InterfaceLayout,
    method: FunctionId,
    function: FunctionId,
) -> Result<hir::MethodBody, Error> {
    let implementation = &report.declarations().implementations()[implementation_id.index()];
    let signature = report
        .function(function)
        .expect("checked source override")
        .signature;
    let contract = report
        .function(method)
        .expect("interface method contract")
        .signature;
    let impl_parameters = super::evidence::implementation_parameters(report, implementation_id);
    let method_parameters: Vec<_> = contract
        .type_parameters
        .iter()
        .filter(|parameter| {
            !layout.parameters.contains(parameter) && Some(**parameter) != layout.self_parameter
        })
        .copied()
        .collect();
    let own_parameters = signature
        .type_parameters
        .iter()
        .filter(|parameter| !impl_parameters.contains(parameter));
    let mut substitutions: std::collections::BTreeMap<_, _> = own_parameters
        .copied()
        .zip(method_parameters)
        .map(|(source, declared)| (source, DeclaredType::Param(declared)))
        .collect();
    for parameter in &impl_parameters {
        substitutions.insert(*parameter, DeclaredType::Param(*parameter));
    }
    let type_arguments = signature
        .type_parameters
        .iter()
        .map(|parameter| types.lower_declared(&substitutions[parameter]))
        .collect::<Result<_, _>>()?;
    let DeclaredType::App(_, applied) = &implementation.interface else {
        unreachable!("checked interface application")
    };
    let mut method_substitutions: std::collections::BTreeMap<_, _> = layout
        .parameters
        .iter()
        .copied()
        .zip(applied.iter().cloned())
        .collect();
    if let Some(parameter) = layout.self_parameter {
        method_substitutions.insert(parameter, implementation.target.clone());
    }
    let method_bounds: Vec<_> = contract
        .bounds
        .iter()
        .map(|(target, interface, mode)| {
            (
                compose_typeinfo::coherence::substitute(target, &method_substitutions),
                compose_typeinfo::coherence::substitute(interface, &method_substitutions),
                *mode,
            )
        })
        .collect();
    let evidence_arguments = signature
        .bounds
        .iter()
        .map(|(target, interface, mode)| {
            let target = compose_typeinfo::coherence::substitute(target, &substitutions);
            let interface = compose_typeinfo::coherence::substitute(interface, &substitutions);
            let satisfies =
                |bound: &(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)| {
                    bound.0 == target
                        && bound.1 == interface
                        && (*mode == compose_typeinfo::EvidenceMode::Dynamic || bound.2 == *mode)
                };
            if let Some(index) = implementation.bounds.iter().position(satisfies) {
                hir::MethodEvidenceSource::Implementation(EvidenceParameterSlot::from_index(index))
            } else {
                let index = method_bounds
                    .iter()
                    .position(satisfies)
                    .expect("checked override bound is supplied by its implementation or method");
                hir::MethodEvidenceSource::Call(EvidenceParameterSlot::from_index(index))
            }
        })
        .collect();
    Ok(hir::MethodBody::Function {
        function: callables.functions[&function],
        type_arguments,
        evidence_arguments,
        argument_slots: compose_typeinfo::semantic::align_parameters(
            &signature.parameters,
            &contract.parameters,
        )
        .expect("checked override callable shape")
        .into_iter()
        .map(|pair| pair.actual_slot)
        .collect(),
    })
}

/// Strengthens the self witness available inside a source interface default body.
pub(super) fn default_body_bounds(
    report: &FileCheckResult,
    function: FunctionId,
    bounds: &mut [hir::EvidenceRequirement],
) {
    for (name, layout) in report.declarations().interfaces() {
        if !layout.methods.contains(&function) {
            continue;
        }
        let signature = report
            .function(function)
            .expect("default method signature")
            .signature;
        for (bound, (target, interface, _)) in bounds.iter_mut().zip(&signature.bounds) {
            if matches!(target, DeclaredType::Param(parameter) if Some(*parameter) == layout.self_parameter)
                && matches!(interface, DeclaredType::App(identity, _) if identity == name)
            {
                bound.concrete = true;
            }
        }
    }
}
