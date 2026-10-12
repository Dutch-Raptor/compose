//! Total callable decisions projected from valid, frozen checking output.

use crate::{CheckedEvidence, FileCheckResult, NormalizedCall, Type};
use compose_resolve::ExprId;
use compose_typeinfo::FunctionId;
use std::collections::BTreeMap;

/// Callable selection retained independently of syntax spelling.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CheckedCallTarget {
    /// Source or library declaration selected by name and member resolution.
    Declaration(FunctionId),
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
                let target =
                    selected.map_or(CheckedCallTarget::Indirect, CheckedCallTarget::Declaration);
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
                let evidence = body
                    .evidence()
                    .get(&normalized.instantiation)
                    .cloned()
                    .unwrap_or_default();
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

    /// Returns a checked decision when the expression denotes a normalized call.
    pub(super) fn get(&self, expression: ExprId) -> Option<&CheckedCall> {
        self.0.get(&expression)
    }
}
