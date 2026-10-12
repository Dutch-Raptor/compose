//! Declaration context and body-local evidence state for interface solving.

use crate::{Origin, Ty};
use compose_typeinfo::{EvidenceMode, TypeName, TypeParameterId};
use std::collections::{HashMap, HashSet};

/// Requirements declared by one interface and instantiated at each application.
#[derive(Clone)]
pub(crate) struct InterfaceRequirement {
    /// Interface parameters in declaration order.
    pub(crate) parameters: Vec<TypeParameterId>,
    /// Bounds whose parameters are substituted by an applied interface.
    pub(crate) bounds: Vec<DeclaredBound>,
}

/// Portable subject, interface, and dispatch mode of a declared bound.
pub(crate) type DeclaredBound = (crate::DeclaredType, crate::DeclaredType, EvidenceMode);

/// One fully lowered relationship for which evidence may be assumed or required.
#[derive(Clone, PartialEq)]
pub(super) struct EvidenceGoal {
    /// Type that must supply the evidence.
    pub(super) target: Ty,
    /// Applied interface that the target must satisfy.
    pub(super) interface: Ty,
    /// Dispatch capability required from the witness.
    pub(super) mode: EvidenceMode,
}

/// Deferred evidence request retained until inference has settled.
pub(super) struct InterfaceObligation {
    /// Relationship to prove.
    pub(super) goal: EvidenceGoal,
    /// Source operation that introduced the requirement.
    pub(super) origin: Origin,
    /// Semantic purpose for which the evidence will be used.
    pub(super) use_site: ObligationUse,
}

/// Determines how a resolved witness is represented in finalized output.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ObligationUse {
    /// Evidence passed to a generic or interface-constrained operation.
    Proof,
    /// Evidence used to convert a concrete producer to an existential value.
    Conversion,
}

/// Read-mostly declarations used to validate and construct interface evidence.
#[derive(Default)]
pub(super) struct InterfaceEnvironment {
    /// Per-interface requirements instantiated when an application is lowered.
    pub(super) requirements: HashMap<TypeName, InterfaceRequirement>,
    /// Applications currently being expanded, used to stop recursive requirements.
    pub(super) active_applications: HashSet<TypeName>,
    /// Names whose applications are existential interface values.
    pub(super) declarations: HashSet<TypeName>,
    /// Coherent implementations in their checked declaration order.
    pub(super) implementations: Vec<compose_typeinfo::InterfaceImplementation<crate::DeclaredType>>,
}

/// Assumptions and deferred proof requests accumulated while checking one body.
#[derive(Default)]
pub(super) struct EvidenceState {
    /// Generic bounds already available to the body.
    pub(super) assumptions: Vec<EvidenceGoal>,
    /// Proofs and conversions resolved after type inference has settled.
    pub(super) obligations: Vec<InterfaceObligation>,
}
