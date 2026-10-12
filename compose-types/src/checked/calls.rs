//! Total callable decisions projected from valid, frozen checking output.

use crate::{CheckedEvidence, FileCheckResult, NormalizedCall, Type};
use compose_resolve::ExprId;
use compose_typeinfo::{EvidenceParameterSlot, FunctionId, InterfaceMethodSlot};
use std::collections::BTreeMap;

/// Callable selection retained independently of syntax spelling.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CheckedCallTarget {
    /// Source or library declaration selected by name and member resolution.
    Declaration(FunctionId),
    /// Interface declaration dispatched through its checked receiver witness.
    Interface {
        /// Selected method declaration whose binders and bounds govern this call.
        method: FunctionId,
        /// Position in the interface's complete callable surface.
        slot: InterfaceMethodSlot,
        /// Callee-bound slot containing the receiver's implementation proof.
        witness: EvidenceParameterSlot,
    },
    /// First-class callable expression, including a closure or local value.
    Indirect,
}

/// A call's complete selection, normalization, substitutions, and evidence.
pub struct CheckedCall {
    /// Authored evaluation identities and checked parameter-slot normalization.
    normalized: NormalizedCall,
    /// Selected declaration or first-class callable, independent of spelling.
    target: CheckedCallTarget,
    /// Complete substitutions in the selected callable's binder order.
    type_arguments: Vec<Type>,
    /// Witnesses in the callable's bound order.
    evidence: Vec<CheckedEvidence>,
}

impl CheckedCall {
    /// Returns the callee, receiver, and declaration-ordered argument slots.
    #[must_use]
    pub const fn normalized(&self) -> &NormalizedCall {
        &self.normalized
    }

    /// Returns the semantic callable choice, including associated members.
    #[must_use]
    pub const fn target(&self) -> CheckedCallTarget {
        self.target
    }

    /// Returns instantiated types in the selected declaration's binder order.
    #[must_use]
    pub fn type_arguments(&self) -> &[Type] {
        &self.type_arguments
    }

    /// Returns the evidence selected for this callee's requirements.
    #[must_use]
    pub fn evidence(&self) -> &[CheckedEvidence] {
        &self.evidence
    }
}

/// Owns the valid-only call index; callers cannot alter a decision independently.
pub(super) struct CheckedCalls(BTreeMap<ExprId, CheckedCall>);

impl CheckedCalls {
    /// Projects each normalized call once, checking declaration joins and substitutions.
    pub(super) fn new(report: &FileCheckResult) -> Self {
        let mut calls = BTreeMap::new();
        let symbols = report.source().resolution().symbol_table();
        for body in report.expressions().bodies().values() {
            for (id, normalized) in body.normalized_calls() {
                let selected = report
                    .expressions()
                    .members()
                    .get(&normalized.callee)
                    .or_else(|| {
                        report
                            .source()
                            .resolution()
                            .expr_to_symbol()
                            .get(&normalized.callee)
                    })
                    .map(|symbol| symbols.canonical(*symbol))
                    .and_then(|symbol| symbols.function_id(symbol));
                let target = Self::target(report, normalized, selected);
                let type_arguments = selected
                    .map(|function| {
                        let signature = report
                            .function(function)
                            .expect("valid call declaration must have a signature")
                            .signature;
                        signature
                            .type_parameters
                            .iter()
                            .map(|parameter| {
                                body.instantiations()
                                    .get(&normalized.instantiation)
                                    .and_then(|substitutions| substitutions.get(parameter))
                                    .expect("valid generic call must have each substitution")
                                    .clone()
                            })
                            .collect()
                    })
                    .unwrap_or_default();
                let evidence = Self::evidence(report, body, normalized, selected);
                calls.insert(
                    *id,
                    CheckedCall {
                        normalized: normalized.clone(),
                        target,
                        type_arguments,
                        evidence,
                    },
                );
            }
        }
        Self(calls)
    }

    /// Projects only the callee's declared requirements, excluding well-formedness proofs.
    fn evidence(
        report: &FileCheckResult,
        body: &crate::TypingResult,
        normalized: &NormalizedCall,
        selected: Option<FunctionId>,
    ) -> Vec<CheckedEvidence> {
        let Some(function) = selected else {
            return Vec::new();
        };
        let signature = report
            .function(function)
            .expect("valid callable signature")
            .signature;
        let substitutions = body.instantiations().get(&normalized.instantiation);
        let apply = |template: &crate::DeclaredType| {
            let ty: Type = template.map_leaves(&mut crate::declared::unreachable_leaf, &mut |_| {
                unreachable!("valid callable bound")
            });
            if let Some(substitutions) = substitutions {
                compose_typeinfo::coherence::substitute(&ty, substitutions)
            } else {
                ty
            }
        };
        let proofs = body
            .evidence()
            .get(&normalized.instantiation)
            .map_or(&[][..], Vec::as_slice);
        signature
            .bounds
            .iter()
            .map(|(target, interface, mode)| {
                let target = apply(target);
                let interface = apply(interface);
                proofs
                    .iter()
                    .find(|proof| {
                        proof.target == target
                            && proof.interface == interface
                            && (*mode == compose_typeinfo::EvidenceMode::Dynamic
                                || proof.mode == *mode)
                    })
                    .expect("valid callable requirement has selected evidence")
                    .clone()
            })
            .collect()
    }

    /// Projects interface dispatch without changing the selected declaration or proof.
    fn target(
        report: &FileCheckResult,
        normalized: &NormalizedCall,
        selected: Option<FunctionId>,
    ) -> CheckedCallTarget {
        let Some(method) = selected else {
            return CheckedCallTarget::Indirect;
        };
        let Some(interface) = report
            .expressions()
            .interface_dispatch()
            .get(&normalized.callee)
        else {
            return CheckedCallTarget::Declaration(method);
        };
        let layout = &report.declarations().interfaces()[interface];
        let slot = layout
            .methods
            .iter()
            .position(|candidate| *candidate == method)
            .expect("selected interface method belongs to its declaration");
        let signature = report
            .function(method)
            .expect("selected method signature")
            .signature;
        let witness = signature.bounds.iter().position(|(target, applied, _)| {
            matches!(target, crate::DeclaredType::Param(parameter) if Some(*parameter) == layout.self_parameter)
                && matches!(applied, crate::DeclaredType::App(name, _) if name == interface)
        }).expect("interface method declares its receiver witness");
        CheckedCallTarget::Interface {
            method,
            slot: InterfaceMethodSlot::from_index(slot),
            witness: EvidenceParameterSlot::from_index(witness),
        }
    }

    /// Returns a checked decision when the expression denotes a normalized call.
    pub(super) fn get(&self, expression: ExprId) -> Option<&CheckedCall> {
        self.0.get(&expression)
    }
}
