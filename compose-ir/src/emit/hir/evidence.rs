//! Translation of selected proofs, with implementation binders kept in declared order.

use super::{Error, TypeLowerer, hir};
use compose_typeinfo::{ImplementationId, TypeParameterId};
use compose_types::{CheckedEvidence, EvidenceSource, FileCheckResult};

/// Lowers complete checked proofs without searching for implementations.
pub(super) struct EvidenceLowerer<'report, 'types> {
    /// Immutable declarations that own implementation and binder identities.
    report: &'report FileCheckResult,
    /// Program-scoped semantic-to-IR type translation.
    types: &'types mut TypeLowerer,
}

impl<'report, 'types> EvidenceLowerer<'report, 'types> {
    /// Uses one checked declaration snapshot and its program's type identities.
    pub(super) const fn new(
        report: &'report FileCheckResult,
        types: &'types mut TypeLowerer,
    ) -> Self {
        Self { report, types }
    }

    /// Preserves a proof's selected source and recursively required witnesses.
    pub(super) fn lower(&mut self, proof: &CheckedEvidence) -> Result<hir::EvidencePlan, Error> {
        Ok(match &proof.source {
            EvidenceSource::Bound { index } => hir::EvidencePlan::Parameter {
                index: *index,
                target: self.types.lower(&proof.target)?,
                interface: self.types.lower(&proof.interface)?,
            },
            EvidenceSource::ExistingValue => hir::EvidencePlan::Dynamic {
                interface: self.types.lower(&proof.interface)?,
            },
            EvidenceSource::Implementation {
                index,
                type_arguments,
                arguments,
            } => {
                let parameters = implementation_parameters(self.report, *index);
                let mut lowered = ecow::EcoVec::with_capacity(parameters.len());
                for parameter in parameters {
                    let argument = type_arguments
                        .iter()
                        .find(|(id, _)| *id == parameter)
                        .ok_or(Error::MissingFact {
                            span: compose_syntax::Span::detached(),
                            fact: "selected implementation binder substitution",
                        })?;
                    lowered.push(self.types.lower(&argument.1)?);
                }
                hir::EvidencePlan::Static {
                    implementation: *index,
                    type_arguments: lowered,
                    arguments: arguments
                        .iter()
                        .map(|proof| self.lower(proof))
                        .collect::<Result<_, _>>()?,
                }
            }
        })
    }
}

/// Returns an implementation's binders ordered by their declaring owner and position.
pub(super) fn implementation_parameters(
    report: &FileCheckResult,
    id: ImplementationId,
) -> Vec<TypeParameterId> {
    let implementation = &report.declarations().implementations()[id.index()];
    let mut parameters = std::collections::BTreeSet::new();
    compose_typeinfo::coherence::parameters(&implementation.target, &mut |id| {
        parameters.insert(id);
    });
    compose_typeinfo::coherence::parameters(&implementation.interface, &mut |id| {
        parameters.insert(id);
    });
    let mut parameters: Vec<_> = parameters.into_iter().collect();
    parameters.sort_by_key(|parameter| {
        let binder = report.declarations().binders()[parameter];
        (binder.owner, binder.index)
    });
    parameters
}
