//! Declaration context and body-local evidence state for interface solving.

use super::{
    BTreeMap, CheckedEvidence, DiagnosticPayload, EvidenceParameterSlot, EvidenceSource, ExprId,
    FinalizedInterfaces, ImplementationId, Origin, Ty, TypeDiagnostic, TypeResolver, Witness,
    WitnessSource, implementation_type,
};
use compose_typeinfo::{AssociatedTypeId, EvidenceMode, TypeName, TypeParameterId};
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

/// `InterfaceEnvironment` supplies immutable declarations for interface evidence solving.
#[derive(Default)]
pub(crate) struct InterfaceEnvironment {
    /// Per-interface requirements instantiated when an application is lowered.
    requirements: HashMap<TypeName, InterfaceRequirement>,
    /// Names whose applications are existential interface values.
    declarations: HashSet<TypeName>,
    /// Coherent implementations in their checked declaration order.
    implementations: Vec<compose_typeinfo::InterfaceImplementation<crate::DeclaredType>>,
    /// Associated types assigned by each implementation, in that implementation's binders.
    pub(super) assignments: BTreeMap<(ImplementationId, AssociatedTypeId), crate::DeclaredType>,
}

/// Assumptions and deferred proof requests accumulated while checking one body.
#[derive(Default)]
pub(super) struct EvidenceState {
    /// Interface applications currently being expanded within this session.
    active_applications: HashSet<TypeName>,
    /// Generic bounds already available to the body.
    assumptions: Vec<EvidenceGoal>,
    /// Proofs and conversions resolved after type inference has settled.
    obligations: Vec<InterfaceObligation>,
}

impl InterfaceEnvironment {
    /// `new` retains interface identities, templates, and application requirements.
    /// The supplied implementations must already be coherent.
    pub(crate) const fn new(
        declarations: HashSet<TypeName>,
        implementations: Vec<compose_typeinfo::InterfaceImplementation<crate::DeclaredType>>,
        assignments: BTreeMap<(ImplementationId, AssociatedTypeId), crate::DeclaredType>,
        requirements: HashMap<TypeName, InterfaceRequirement>,
    ) -> Self {
        Self {
            requirements,
            declarations,
            implementations,
            assignments,
        }
    }
}

impl TypeResolver {
    /// Expands the declaration-site requirements of one interface application.
    pub(crate) fn require_well_formed(
        &mut self,
        name: &compose_typeinfo::TypeName,
        arguments: &[Ty],
        origin: &Origin,
    ) {
        use crate::declared::LowerDeclared;
        let Some(requirement) = self.interfaces.requirements.get(name).cloned() else {
            return;
        };
        if !self.evidence.active_applications.insert(name.clone()) {
            return;
        }
        let substitutions = requirement
            .parameters
            .into_iter()
            .zip(arguments.iter().cloned())
            .collect();
        for (subject, interface, mode) in requirement.bounds {
            let subject = subject.lower(self, origin, &substitutions);
            let interface = interface.lower(self, origin, &substitutions);
            self.require_bound(subject, interface, mode, origin.clone());
        }
        self.evidence.active_applications.remove(name);
    }

    /// Adds evidence already supplied by the declaration being checked.
    pub(crate) fn assume_bound(
        &mut self,
        ty: Ty,
        interface: Ty,
        mode: compose_typeinfo::EvidenceMode,
    ) {
        self.evidence.assumptions.push(EvidenceGoal {
            target: ty,
            interface,
            mode,
        });
    }

    /// Reports whether a declared bound already supplies `target: interface`.
    pub(super) fn assumes(&self, target: &Ty, interface: &Ty) -> bool {
        self.evidence.assumptions.iter().any(|bound| {
            self.normalized(&bound.target) == *target
                && self.normalized(&bound.interface) == *interface
        })
    }

    /// Defers a proof obligation until inference has resolved its participating types.
    pub(crate) fn require_bound(
        &mut self,
        ty: Ty,
        interface: Ty,
        mode: compose_typeinfo::EvidenceMode,
        origin: Origin,
    ) {
        self.evidence.obligations.push(InterfaceObligation {
            goal: EvidenceGoal {
                target: ty,
                interface,
                mode,
            },
            origin,
            use_site: ObligationUse::Proof,
        });
    }

    /// Matches a portable implementation pattern and captures its binder substitutions.
    pub(super) fn matches_template(
        &self,
        template: &crate::DeclaredType,
        actual: &Ty,
        substitutions: &mut BTreeMap<TypeParameterId, Ty>,
    ) -> bool {
        let actual = self.head(actual);
        match (template, &actual) {
            (crate::DeclaredType::Param(id), _) => {
                if let Some(previous) = substitutions.get(id) {
                    self.head(previous) == actual
                } else {
                    substitutions.insert(*id, actual);
                    true
                }
            }
            (crate::DeclaredType::Int, Ty::Int)
            | (crate::DeclaredType::Bool, Ty::Bool)
            | (crate::DeclaredType::Str, Ty::Str)
            | (crate::DeclaredType::Unit, Ty::Unit) => true,
            (crate::DeclaredType::App(a, args), Ty::App(b, actuals)) => {
                a == b
                    && args.len() == actuals.len()
                    && args
                        .iter()
                        .zip(actuals)
                        .all(|(t, a)| self.matches_template(t, a, substitutions))
            }
            (crate::DeclaredType::Fn(parameters, result), Ty::Fn(actuals, actual_result)) => {
                compose_typeinfo::semantic::align_parameters(parameters, actuals).is_some_and(
                    |pairs| {
                        pairs.into_iter().all(|pair| {
                            self.matches_template(&pair.expected.ty, &pair.actual.ty, substitutions)
                        })
                    },
                ) && self.matches_template(result, actual_result, substitutions)
            }
            _ => false,
        }
    }

    /// Builds a finite proof tree from existing bounds or coherent implementations.
    pub(super) fn witness(
        &self,
        actual: &Ty,
        interface: &Ty,
        mode: compose_typeinfo::EvidenceMode,
        active: &mut Vec<EvidenceGoal>,
    ) -> Result<Witness, compose_typeinfo::EvidenceFailure> {
        if active.len() >= 64 {
            return Err(compose_typeinfo::EvidenceFailure::Exhausted);
        }
        let actual = self.normalized(actual);
        let interface = self.normalized(interface);
        if mode == compose_typeinfo::EvidenceMode::Dynamic && actual == interface {
            return Ok(Witness {
                target: actual,
                interface,
                mode,
                source: WitnessSource::ExistingValue,
            });
        }
        if let Some(index) = self.bound_slot(&actual, &interface, mode) {
            return Ok(Witness {
                target: actual,
                interface,
                mode,
                source: WitnessSource::Bound { index },
            });
        }
        let goal = EvidenceGoal {
            target: actual.clone(),
            interface: interface.clone(),
            mode,
        };
        if active.contains(&goal) {
            return Err(compose_typeinfo::EvidenceFailure::Cycle);
        }
        active.push(goal);
        let mut failure = compose_typeinfo::EvidenceFailure::Missing;
        for (index, implementation) in self.implementation_candidates() {
            let mut substitutions = BTreeMap::new();
            if !self.matches_template(&implementation.target, &actual, &mut substitutions)
                || !self.matches_template(&implementation.interface, &interface, &mut substitutions)
            {
                continue;
            }
            let mut arguments = Vec::with_capacity(implementation.bounds.len());
            for (ty, i, mode) in &implementation.bounds {
                match self.witness(
                    &compose_typeinfo::coherence::substitute(
                        &implementation_type(ty),
                        &substitutions,
                    ),
                    &compose_typeinfo::coherence::substitute(
                        &implementation_type(i),
                        &substitutions,
                    ),
                    *mode,
                    active,
                ) {
                    Ok(argument) => arguments.push(argument),
                    Err(reason) => {
                        arguments.clear();
                        if reason != compose_typeinfo::EvidenceFailure::Missing {
                            failure = reason;
                        }
                        break;
                    }
                }
            }
            if arguments.len() == implementation.bounds.len() {
                active.pop();
                return Ok(Witness {
                    target: actual,
                    interface,
                    mode,
                    source: WitnessSource::Implementation {
                        index,
                        arguments,
                        substitutions,
                    },
                });
            }
        }
        active.pop();
        Err(failure)
    }

    /// Finds the declaration-order evidence parameter satisfying one goal.
    pub(super) fn bound_slot(
        &self,
        actual: &Ty,
        interface: &Ty,
        mode: compose_typeinfo::EvidenceMode,
    ) -> Option<EvidenceParameterSlot> {
        let index = self.evidence.assumptions.iter().position(|bound| {
            self.normalized(&bound.interface) == *interface
                && self.normalized(&bound.target) == *actual
                && (mode == compose_typeinfo::EvidenceMode::Dynamic || bound.mode == mode)
        })?;
        Some(EvidenceParameterSlot::from_index(index))
    }

    /// Iterates implementations together with their stable table identities.
    pub(super) fn implementation_candidates(
        &self,
    ) -> impl Iterator<
        Item = (
            ImplementationId,
            &compose_typeinfo::InterfaceImplementation<crate::DeclaredType>,
        ),
    > {
        self.interfaces
            .implementations
            .iter()
            .enumerate()
            .map(|(index, implementation)| (ImplementationId::from_index(index), implementation))
    }

    /// Finalizes an internal witness into portable lowering evidence.
    pub(super) fn checked_evidence(&self, witness: &Witness) -> CheckedEvidence {
        let source = match &witness.source {
            WitnessSource::ExistingValue => EvidenceSource::ExistingValue,
            WitnessSource::Bound { index } => EvidenceSource::Bound { index: *index },
            WitnessSource::Implementation {
                index,
                arguments,
                substitutions,
            } => EvidenceSource::Implementation {
                index: *index,
                type_arguments: substitutions
                    .iter()
                    .map(|(parameter, ty)| (*parameter, self.output(ty, None)))
                    .collect(),
                arguments: arguments
                    .iter()
                    .map(|argument| self.checked_evidence(argument))
                    .collect(),
            },
        };
        CheckedEvidence {
            target: self.output(&witness.target, None),
            interface: self.output(&witness.interface, None),
            mode: witness.mode,
            source,
        }
    }

    /// Reports whether discovery may find either declared or implemented evidence.
    pub(crate) fn supports_interface(
        &self,
        actual: &Ty,
        interface: &compose_typeinfo::TypeName,
    ) -> bool {
        // Discovery chooses declarations, not an overload for each applied argument.
        // The instantiated signature submits the complete applied obligation.
        let actual = self.head(actual);
        let is_interface_value = matches!(&actual, Ty::App(name, _) if name == interface);
        let has_declared_bound = self.evidence.assumptions.iter().any(|bound| {
            self.head(&bound.target) == actual
                && matches!(&bound.interface, Ty::App(name, _) if name == interface)
        });
        let has_matching_implementation = self.interfaces.implementations.iter().any(|implementation| {
                matches!(&implementation.interface, crate::DeclaredType::App(name, _) if name == interface)
                    && self.matches_template(&implementation.target, &actual, &mut BTreeMap::new())
            });

        is_interface_value || has_declared_bound || has_matching_implementation
    }

    /// Reports whether a value carries an interface directly or through a bound.
    pub(crate) fn declares_interface(
        &self,
        actual: &Ty,
        interface: &compose_typeinfo::TypeName,
    ) -> bool {
        let actual = self.head(actual);
        let is_interface_value = matches!(&actual, Ty::App(name, _) if name == interface);
        let has_declared_bound = self.evidence.assumptions.iter().any(|bound| {
            self.head(&bound.target) == actual
                && matches!(&bound.interface, Ty::App(name, _) if name == interface)
        });
        is_interface_value || has_declared_bound
    }

    /// Returns the unique known application of an interface for a target, if any.
    pub(crate) fn known_interface(
        &self,
        actual: &Ty,
        identity: &compose_typeinfo::TypeName,
        required: compose_typeinfo::EvidenceMode,
    ) -> Option<Ty> {
        let actual = self.normalized(actual);
        if matches!(&actual,Ty::App(name,_) if name == identity) {
            return Some(actual);
        }
        let mut applications: Vec<_> = self
            .evidence
            .assumptions
            .iter()
            .filter(|bound| {
                self.normalized(&bound.target) == actual
                    && matches!(&bound.interface,Ty::App(name,_) if name == identity)
                    && (required == compose_typeinfo::EvidenceMode::Dynamic
                        || bound.mode == required)
            })
            .map(|bound| self.normalized(&bound.interface))
            .collect();
        for implementation in &self.interfaces.implementations {
            if !matches!(&implementation.interface,crate::DeclaredType::App(name,_) if name == identity)
            {
                continue;
            }
            let mut substitutions = BTreeMap::new();
            if !self.matches_template(&implementation.target, &actual, &mut substitutions) {
                continue;
            }
            let mut constrained = true;
            compose_typeinfo::coherence::parameters(&implementation.interface, &mut |id| {
                if !substitutions.contains_key(&id) {
                    constrained = false;
                }
            });
            if !constrained {
                continue;
            }
            let interface: Ty = implementation
                .interface
                .map_leaves(&mut crate::declared::unreachable_leaf, &mut |_| {
                    unreachable!("checked declaration")
                });
            applications.push(compose_typeinfo::coherence::substitute(
                &interface,
                &substitutions,
            ));
        }
        let mut unique = Vec::new();
        for application in applications {
            if !unique.contains(&application) {
                unique.push(application);
            }
        }
        (unique.len() == 1).then(|| unique.remove(0))
    }

    /// Return the expected existential type while retaining the concrete producer.
    pub(crate) fn existential(&mut self, expected: &Ty, actual: &Ty, origin: Origin) -> Option<Ty> {
        let Ty::App(interface, args) = self.head(expected) else {
            return None;
        };
        if !self.interfaces.declarations.contains(&interface) || self.head(actual) == Ty::Never {
            return None;
        }
        if self.head(actual) != Ty::App(interface.clone(), args.clone()) {
            self.evidence.obligations.push(InterfaceObligation {
                goal: EvidenceGoal {
                    target: actual.clone(),
                    interface: Ty::App(interface.clone(), args.clone()),
                    mode: compose_typeinfo::EvidenceMode::Dynamic,
                },
                origin,
                use_site: ObligationUse::Conversion,
            });
        }
        Some(Ty::App(interface, args))
    }

    /// Resolves deferred evidence and records missing-implementation diagnostics.
    pub(super) fn finalize_interfaces(&mut self) -> FinalizedInterfaces {
        let mut coercions = BTreeMap::new();
        let mut evidence: BTreeMap<ExprId, Vec<CheckedEvidence>> = BTreeMap::new();
        let mut failed = std::collections::HashSet::new();
        for obligation in &self.evidence.obligations {
            let proof = self.witness(
                &obligation.goal.target,
                &obligation.goal.interface,
                obligation.goal.mode,
                &mut Vec::new(),
            );
            if let Ok(witness) = proof {
                let checked = self.checked_evidence(&witness);
                match obligation.use_site {
                    ObligationUse::Proof => evidence
                        .entry(obligation.origin.expression)
                        .or_default()
                        .push(checked),
                    ObligationUse::Conversion => {
                        if checked.target == checked.interface {
                            continue;
                        }
                        let conversion = super::CheckedCoercion::new(checked);
                        if let Some(previous) = coercions.get(&obligation.origin.expression) {
                            let previous: &super::CheckedCoercion = previous;
                            assert_eq!(previous.source(), conversion.source());
                            assert_eq!(previous.interface(), conversion.interface());
                        } else {
                            coercions.insert(obligation.origin.expression, conversion);
                        }
                    }
                }
            } else if self
                .output(&obligation.goal.target, None)
                .unknown_paths(|_| true)
                .is_empty()
                && failed.insert((
                    obligation.origin.expression,
                    obligation.goal.interface.to_string(),
                ))
            {
                let id = self.diagnostics.next_id();
                self.diagnostics.push(TypeDiagnostic {
                    id,
                    payload: DiagnosticPayload::MissingImplementation {
                        actual: self.output(&obligation.goal.target, None),
                        interface: self.output(&obligation.goal.interface, None),
                        concrete: obligation.goal.mode == compose_typeinfo::EvidenceMode::Concrete,
                        failure: proof.expect_err("failed evidence"),
                    },
                    origin: obligation.origin.clone(),
                    inference: None,
                    path: vec![],
                });
            }
        }
        FinalizedInterfaces {
            evidence,
            coercions,
        }
    }
}
