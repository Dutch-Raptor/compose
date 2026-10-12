//! Reachability and instance identities for generic HIR to concrete MIR lowering.

use crate::{HirFunctionId, ImplementationId, TypeId};
use ecow::EcoVec;
use serde::{Deserialize, Serialize};

/// Canonical key for one monomorphic function instance.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct InstanceKey {
    /// Generic HIR function being instantiated.
    pub function: HirFunctionId,
    /// Concrete arguments in generic binder order.
    pub types: EcoVec<TypeId>,
    /// Canonical static evidence arguments in bound order.
    pub evidence: EcoVec<EvidenceArgument>,
}

/// Evidence identity that participates in monomorphic instance selection.
#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum EvidenceArgument {
    /// Coherent static implementation and its nested evidence.
    Static {
        implementation: ImplementationId,
        /// Selected implementation substitutions in its declaring-binder order.
        type_arguments: EcoVec<TypeId>,
        arguments: EcoVec<Self>,
    },
    /// Existential witness keyed by its applied interface type.
    Dynamic { interface: TypeId },
}

/// Failure to form a finite concrete instance graph.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    /// Recursive calls keep changing concrete arguments and therefore cannot
    /// produce a finite set of instances.
    PolymorphicRecursion { cycle: Vec<InstanceKey> },
}
