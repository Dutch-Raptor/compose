//! External identities and their portable linkage contracts are registered together.

use super::{Error, FunctionId, TypeLowerer, hir};
use crate::ExternalDeclarationId;
use ecow::EcoVec;
use std::collections::HashMap;

/// Owns stable external IDs and guarantees that each has a retained declaration.
#[derive(Default)]
pub(super) struct ExternalDeclarations {
    ids: HashMap<FunctionId, ExternalDeclarationId>,
    declarations: EcoVec<hir::ExternalDeclaration>,
}

impl ExternalDeclarations {
    /// Registers a runtime declaration before publishing its callable identity.
    pub(super) fn select(
        &mut self,
        function: FunctionId,
        report: &compose_types::FileCheckResult,
        types: &mut TypeLowerer,
    ) -> Result<ExternalDeclarationId, Error> {
        if let Some(id) = self.ids.get(&function) {
            return Ok(*id);
        }
        let declaration = report
            .function(function)
            .expect("checked callable has a signature");
        let signature = declaration.signature;
        let contract = hir::ExternalDeclaration {
            name: declaration.symbol.metadata().name.clone(),
            signature: types.lower_declared(&compose_types::DeclaredType::Fn(
                signature.parameters.clone(),
                Box::new(signature.result.clone()),
            ))?,
            type_parameters: signature
                .type_parameters
                .iter()
                .map(|parameter| {
                    types
                        .parameter(*parameter)
                        .expect("registered generic binder")
                })
                .collect(),
            evidence_parameters: super::emit_bounds(&signature.bounds, types)?,
        };
        let id = ExternalDeclarationId::from_index(self.declarations.len());
        self.declarations.push(contract);
        self.ids.insert(function, id);
        Ok(id)
    }

    /// Transfers all linkage contracts in external identity order.
    pub(super) fn finish(self) -> EcoVec<hir::ExternalDeclaration> {
        self.declarations
    }
}
