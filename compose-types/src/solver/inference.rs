//! Transactional storage for one body's inference graph and source origins.

use super::Variable;
use crate::storage::{IdStore, OriginId};
use crate::{Origin, TyVarId, Unknown};
use compose_typeinfo::TypeParameterId;
use std::collections::BTreeMap;

/// Mutable inference graph together with the output state derived from it.
pub(super) struct InferenceState {
    /// Body-owned variables and their accepted bindings.
    pub(super) variables: IdStore<TyVarId, Variable>,
    /// Append-only source requirements; insertion order defines precedence.
    pub(super) origins: IdStore<OriginId, Origin>,
    /// Finalized unavailable leaves, keyed by unresolved representative identity.
    pub(super) unknowns: BTreeMap<TyVarId, Unknown>,
    /// Variables whose bindings committed since obligations were last serviced.
    committed_bindings: Vec<TyVarId>,
}

/// Rollback point for mutations performed by one atomic equality.
pub(super) struct InferenceCheckpoint {
    /// Complete variable graph before the tentative equality began.
    variables: IdStore<TyVarId, Variable>,
    /// Length to which the committed-binding notification queue is restored.
    committed_bindings: usize,
}

impl InferenceState {
    /// Creates an empty inference graph for one body.
    pub(super) fn new() -> Self {
        Self {
            variables: IdStore::new(),
            origins: IdStore::new(),
            unknowns: BTreeMap::new(),
            committed_bindings: Vec::new(),
        }
    }

    /// Captures the state changed transactionally by an equality.
    pub(super) fn checkpoint(&self) -> InferenceCheckpoint {
        InferenceCheckpoint {
            variables: self.variables.clone(),
            committed_bindings: self.committed_bindings.len(),
        }
    }

    /// Restores tentative bindings while retaining append-only source origins.
    pub(super) fn rollback(&mut self, checkpoint: InferenceCheckpoint) {
        self.variables = checkpoint.variables;
        self.committed_bindings
            .truncate(checkpoint.committed_bindings);
    }

    /// Merges identity metadata from an alias into its surviving representative.
    ///
    /// Annotation ownership and generic-parameter provenance both retain the
    /// earliest source origin in the equivalence class.
    pub(super) fn merge_identity(&mut self, alias: TyVarId, representative: TyVarId) {
        let alias_parameter = self.variables[alias].parameter;
        let alias_owner = self.variables[alias].owner;
        let representative = &mut self.variables[representative];

        representative.parameter = earliest_parameter(representative.parameter, alias_parameter);
        representative.owner = representative.owner.min(alias_owner);
    }

    /// Records a binding that may wake deferred member obligations.
    pub(super) fn record_binding(&mut self, variable: TyVarId) {
        self.committed_bindings.push(variable);
    }

    /// Drains distinct bindings committed since the previous call.
    pub(super) fn take_committed_bindings(&mut self) -> Vec<TyVarId> {
        let mut bindings = std::mem::take(&mut self.committed_bindings);
        bindings.sort_unstable();
        bindings.dedup();
        bindings
    }
}

/// Chooses the generic parameter introduced at the earlier source origin.
fn earliest_parameter(
    current: Option<(OriginId, TypeParameterId)>,
    incoming: Option<(OriginId, TypeParameterId)>,
) -> Option<(OriginId, TypeParameterId)> {
    match (current, incoming) {
        (Some(current), Some(incoming)) => {
            Some(std::cmp::min_by_key(current, incoming, |parameter| {
                parameter.0
            }))
        }
        (Some(parameter), None) | (None, Some(parameter)) => Some(parameter),
        (None, None) => None,
    }
}
