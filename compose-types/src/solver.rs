//! AST-independent equality solving, inference, provenance, and finalization.
//!
//! Callers submit semantic operations in source order. Each equality is atomic:
//! failure rolls back facts learned by that equality while retaining prior facts.
//! Finalization removes all live inference variables from returned types.

use crate::model::SignatureValidity;
use crate::storage::{IdStore, OriginId};
use crate::{
    Argument, Branch, Completion, DiagnosticId, DiagnosticPayload, Diagnostics, InferenceEvidence,
    Origin, OriginKind, Outcome, Signature, Ty, TyVarId, Type, TypeDiagnostic, TypePath, Unknown,
};
use compose_resolve::{ExprId, SymbolId};
use compose_typeinfo::{
    EvidenceParameterSlot, FunctionId, FunctionParameterSlot, ImplementationId, TypeArgumentSlot,
    TypeParameterId,
};
use std::collections::{BTreeMap, BTreeSet, HashMap};

mod interfaces;

pub(crate) use interfaces::{DeclaredBound, InterfaceRequirement};
use interfaces::{
    EvidenceGoal, EvidenceState, InterfaceEnvironment, InterfaceObligation, ObligationUse,
};

/// Result of interpreting a type as a callable after following inference bindings.
enum CallableResolution {
    /// Callable parameter contract and result type.
    Callable {
        /// Parameters in declared matching order.
        parameters: Vec<compose_typeinfo::FunctionParameter<Ty>>,
        /// Value produced by a successful call.
        result: Ty,
    },
    /// Recovery type explaining why the callee cannot currently be called.
    Unavailable(Ty),
}

/// One recursive structural comparison and the provenance carried into it.
struct UnificationContext<'a> {
    /// Type required by the earlier source constraint.
    expected: &'a Ty,
    /// Type supplied by the current source operation.
    actual: &'a Ty,
    /// Origin of the equality currently being attempted.
    current: OriginId,
    /// Establishments known for components of `expected`.
    expected_provenance: &'a Provenance,
    /// Establishments known for components of `actual`.
    actual_provenance: &'a Provenance,
    /// First concrete establishment retained for a possible diagnostic.
    establishment: Option<(OriginId, Ty)>,
    /// Route from the outer equality to this comparison.
    path: Vec<TypePath>,
}

/// Converts a validated portable implementation type into solver-owned form.
fn implementation_type(ty: &crate::DeclaredType) -> Ty {
    ty.map_leaves(&mut crate::declared::unreachable_leaf, &mut |_| {
        unreachable!("validated implementation")
    })
}

/// A failed structural match, captured before its transaction is rolled back.
struct Conflict {
    /// Concrete reason that rejects the whole equality.
    reason: ConflictReason,
    /// Conflicting leaf types, rather than the enclosing function/vector.
    expected: Ty,
    /// The incompatible type supplied by the operation being checked.
    actual: Ty,
    /// First establishment of the required fact, or of the supplied fact when
    /// the requirement is concrete. Tentative facts from this equality are excluded.
    establishment: Option<(OriginId, Ty)>,
    /// Route from the equality's outer type to the conflicting leaf.
    path: Vec<TypePath>,
}

/// Failures that can arise from structural equality, excluding calls/finalization.
enum ConflictReason {
    /// Two concrete leaves have different type identities.
    Mismatch,
    /// Binding a variable would make it contain itself.
    InfiniteType,
    /// Structural functions or applications contain different item counts.
    Arity {
        /// Count required by the established type.
        expected: usize,
        /// Count supplied by the current type.
        actual: usize,
    },
}

/// Final type information and diagnostics for one body, including partial results.
#[derive(Debug)]
#[must_use]
pub struct TypingResult {
    /// Calls normalized into declared parameter-slot order.
    pub normalized_calls: BTreeMap<ExprId, crate::NormalizedCall>,
    /// Expressions that denote readable or mutable storage.
    pub place_capabilities: BTreeMap<ExprId, crate::PlaceCapability>,
    /// Lambda environment slots in resolver-defined capture order.
    pub captures: BTreeMap<ExprId, Vec<crate::TypedCapture>>,
    /// Portable substitutions for each callable use, including enclosing rigid binders.
    pub instantiations: BTreeMap<ExprId, BTreeMap<TypeParameterId, Type>>,
    /// Checked relationships; generic assumptions remain symbolic.
    pub evidence: BTreeMap<ExprId, Vec<CheckedEvidence>>,
    /// Concrete-to-interface conversions, separate from the expression's own type.
    pub coercions: BTreeMap<ExprId, (Type, compose_typeinfo::TypeName, Option<ImplementationId>)>,
    /// Recorded normal expressions; never contains live inference variables.
    pub expression_types: BTreeMap<ExprId, Type>,
    /// Monomorphic local types, keyed by the name resolver's binding identities.
    pub binding_types: BTreeMap<SymbolId, Type>,
    /// Expressions with no normal value, kept distinct from missing type information.
    pub non_completing: BTreeSet<ExprId>,
    /// Errors emitted by this body; imported causes live in the file's table.
    pub diagnostics: Diagnostics,
    /// Earlier-stage errors owned by the enclosing file check, never re-emitted here.
    pub external_errors: BTreeSet<DiagnosticId>,
}

/// A checked relationship retained for interpreter/backend lowering.
#[derive(Debug, Clone)]
pub struct CheckedEvidence {
    /// Type that supplies the implementation evidence.
    pub target: Type,
    /// Interface application proven for `target`.
    pub interface: Type,
    /// Dispatch capability guaranteed by the proof.
    pub mode: compose_typeinfo::EvidenceMode,
    /// Origin of the witness and every nested requirement needed to construct it.
    pub source: EvidenceSource,
}

impl CheckedEvidence {
    /// Returns the outer selected implementation, if this proof uses one.
    #[must_use]
    pub const fn implementation(&self) -> Option<ImplementationId> {
        match &self.source {
            EvidenceSource::Implementation { index, .. } => Some(*index),
            EvidenceSource::ExistingValue | EvidenceSource::Bound { .. } => None,
        }
    }
}

/// Checked source from which lowering obtains an implementation witness.
#[derive(Debug, Clone)]
pub enum EvidenceSource {
    /// The value already carries the requested existential witness.
    ExistingValue,
    /// A generic declaration supplies the witness through this bound slot.
    Bound { index: EvidenceParameterSlot },
    /// A coherent implementation supplies the witness after its requirements.
    Implementation {
        /// Index into the checked file's implementation table.
        index: ImplementationId,
        /// Proofs for the implementation's declared bounds, in declaration order.
        arguments: Vec<CheckedEvidence>,
    },
}

/// Internal proof tree that still contains body-owned solver types.
#[derive(Clone, Debug)]
struct Witness {
    /// Type supplying the proof.
    target: Ty,
    /// Applied interface proven for the target.
    interface: Ty,
    /// Dispatch capability supplied by the witness.
    mode: compose_typeinfo::EvidenceMode,
    /// Assumption or implementation from which the proof was built.
    source: WitnessSource,
}

/// Internal source of a witness before types are finalized for output.
#[derive(Clone, Debug)]
enum WitnessSource {
    /// The value already has the requested existential interface type.
    ExistingValue,
    /// A generic declaration supplies the proof through one evidence parameter.
    Bound {
        /// Declaration-order evidence slot.
        index: EvidenceParameterSlot,
    },
    /// A coherent implementation and its recursively proven requirements.
    Implementation {
        /// Position in the checked implementation table.
        index: ImplementationId,
        /// Witnesses for the implementation's own bounds.
        arguments: Vec<Witness>,
    },
}

impl TypingResult {
    /// Whether inference completed without errors or unaccounted-for holes.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        self.diagnostics.is_empty() && self.external_errors.is_empty()
    }
}

/// Provenance mirrors type structure. A component owns one establishment;
/// structural/alias transfers reuse it instead of recording traversal history.
#[derive(Clone, Default)]
struct Provenance {
    establishment: Option<OriginId>,
    components: BTreeMap<TypePath, Self>,
}

impl Provenance {
    /// Returns provenance for one child component, or an empty component.
    fn component(&self, path: TypePath) -> Self {
        self.components.get(&path).cloned().unwrap_or_default()
    }

    /// Merges establishments without replacing facts already known locally.
    fn inherit(&mut self, other: &Self) {
        self.establishment = other.establishment.or(self.establishment);
        for (path, component) in &other.components {
            self.components.entry(*path).or_default().inherit(component);
        }
    }
}

/// One mutable inference node; a binding can point to another node or a structure.
#[derive(Clone)]
struct Variable {
    /// Earliest instantiated generic binder, retained only for annotation suggestions.
    parameter: Option<(OriginId, TypeParameterId)>,
    /// Accepted substitution, or `None` while the representative is unresolved.
    binding: Option<Ty>,
    /// First establishments for known components; unresolved aliases carry none.
    provenance: Provenance,
    /// Earliest definition to annotate if this equivalence class remains unresolved.
    owner: OriginId,
    /// Existing errors that explain incompleteness without blocking later inference.
    dependencies: Vec<DiagnosticId>,
}

/// Independent unresolved holes that can be addressed by one annotation.
struct IncompleteDefinition {
    /// Earliest shared annotation location among these holes.
    origin: OriginId,
    /// Distinct unresolved representatives; grouping never equates them.
    variables: Vec<TyVarId>,
}

/// Portable interface evidence and conversions produced during finalization.
struct FinalizedInterfaces {
    /// Proofs grouped by the expression that requested them.
    evidence: BTreeMap<ExprId, Vec<CheckedEvidence>>,
    /// Existential conversions grouped by their producer expression.
    coercions: BTreeMap<ExprId, (Type, compose_typeinfo::TypeName, Option<ImplementationId>)>,
}

/// One body, with requirements submitted in semantic source order.
///
/// Types containing inference variables or error holes belong exclusively to
/// the session that created them. Passing one to another session is API misuse
/// and panics; ordinary source type errors produce structured diagnostics.
pub struct TypeResolver {
    /// Declaration context used by interface application and evidence search.
    interfaces: InterfaceEnvironment,
    /// Body-local evidence assumptions and deferred obligations.
    evidence: EvidenceState,
    instantiations: BTreeMap<ExprId, BTreeMap<TypeParameterId, Ty>>,
    /// Transactional inference state, indexed only by body-owned variable IDs.
    variables: IdStore<TyVarId, Variable>,
    /// Types registered for later projection into the expression table.
    expressions: BTreeMap<ExprId, Ty>,
    /// Append-only source requirements; insertion order defines precedence.
    origins: IdStore<OriginId, Origin>,
    /// Failures are retained even when inference from their equality rolls back.
    diagnostics: Diagnostics,
    /// Finalized unavailable leaves, keyed by unresolved representative identity.
    unknowns: BTreeMap<TyVarId, Unknown>,
    /// Monomorphic local values; references reuse the same inference nodes.
    bindings: BTreeMap<SymbolId, Ty>,
    /// Declared callable types; references instantiate their generic parameters.
    signatures: BTreeMap<FunctionId, Signature>,
    /// Rigid declared result of the function currently being checked, if supplied.
    return_type: Option<Ty>,
    /// Producer-supplied completion information for expressions with no value.
    non_completing: BTreeSet<ExprId>,
    /// Portable causes imported without transferring another body's variables.
    external_errors: BTreeSet<DiagnosticId>,
    /// Source-ordered candidate annotation locations; no effect on constraints.
    annotation_sites: Vec<(crate::AnnotationSite, Ty)>,
    /// Variables whose bindings committed since the body last serviced obligations.
    committed_bindings: Vec<TyVarId>,
}

impl Default for TypeResolver {
    fn default() -> Self {
        Self {
            interfaces: InterfaceEnvironment::default(),
            evidence: EvidenceState::default(),
            instantiations: BTreeMap::new(),
            variables: IdStore::new(),
            origins: IdStore::new(),
            diagnostics: Diagnostics::new(),
            expressions: BTreeMap::new(),
            unknowns: BTreeMap::new(),
            bindings: BTreeMap::new(),
            signatures: BTreeMap::new(),
            return_type: None,
            non_completing: BTreeSet::new(),
            external_errors: BTreeSet::new(),
            annotation_sites: Vec::new(),
            committed_bindings: Vec::new(),
        }
    }
}

impl TypeResolver {
    /// Replaces the interface requirements used when lowering applications.
    pub(crate) fn set_interface_requirements(
        &mut self,
        requirements: &HashMap<compose_typeinfo::TypeName, InterfaceRequirement>,
    ) {
        self.interfaces.requirements.clone_from(requirements);
    }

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
        if !self.interfaces.active_applications.insert(name.clone()) {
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
        self.interfaces.active_applications.remove(name);
    }
    /// Records the concrete binder substitutions chosen for one callable use.
    pub(crate) fn record_instantiation(
        &mut self,
        expression: ExprId,
        substitutions: BTreeMap<TypeParameterId, Ty>,
    ) {
        self.instantiations.insert(expression, substitutions);
    }
    /// Resolves inference-variable heads throughout a type without finalizing holes.
    fn normalized(&self, ty: &Ty) -> Ty {
        match self.head(ty) {
            Ty::App(name, args) => Ty::App(name, args.iter().map(|t| self.normalized(t)).collect()),
            Ty::Fn(parameters, result) => Ty::Fn(
                parameters
                    .iter()
                    .map(|p| p.map_type(self.normalized(&p.ty)))
                    .collect(),
                Box::new(self.normalized(&result)),
            ),
            other => other,
        }
    }
    /// Replaces the interface declarations available to this body.
    pub(crate) fn set_interfaces(
        &mut self,
        names: std::collections::HashSet<compose_typeinfo::TypeName>,
        implementations: Vec<compose_typeinfo::InterfaceImplementation<crate::DeclaredType>>,
    ) {
        self.interfaces.declarations = names;
        self.interfaces.implementations = implementations;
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
    fn matches_template(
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
                parameters.len() == actuals.len()
                    && parameters.iter().zip(actuals).all(|(parameter, actual)| {
                        parameter.mode == actual.mode
                            && self.matches_template(&parameter.ty, &actual.ty, substitutions)
                    })
                    && self.matches_template(result, actual_result, substitutions)
            }
            _ => false,
        }
    }

    /// Builds a finite proof tree from existing bounds or coherent implementations.
    fn witness(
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
                    source: WitnessSource::Implementation { index, arguments },
                });
            }
        }
        active.pop();
        Err(failure)
    }

    /// Finds the declaration-order evidence parameter satisfying one goal.
    fn bound_slot(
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
    fn implementation_candidates(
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
    fn checked_evidence(&self, witness: &Witness) -> CheckedEvidence {
        let source = match &witness.source {
            WitnessSource::ExistingValue => EvidenceSource::ExistingValue,
            WitnessSource::Bound { index } => EvidenceSource::Bound { index: *index },
            WitnessSource::Implementation { index, arguments } => EvidenceSource::Implementation {
                index: *index,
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
    /// Records a source location that may explain unresolved variables at finalization.
    pub(crate) fn record_annotation_site(&mut self, site: crate::AnnotationSite, ty: Ty) {
        self.annotation_sites.push((site, ty));
    }

    /// Drains distinct variables whose bindings committed since the previous call.
    pub(crate) fn take_committed_bindings(&mut self) -> Vec<TyVarId> {
        let mut bindings = std::mem::take(&mut self.committed_bindings);
        bindings.sort_unstable();
        bindings.dedup();
        bindings
    }

    /// Return the source that introduced an inference variable without resolving
    /// through it. Deferred operations use this to keep diagnostics attached to
    /// the expression that supplied a value, rather than to the operation that
    /// happened to wake up later.
    pub(crate) fn owner_origin(&self, ty: &Ty) -> Option<Origin> {
        let Ty::Var(variable) = ty else {
            return None;
        };
        Some(self.origins[self.variables[*variable].owner].clone())
    }
    /// Create an empty body session for manually submitted typing operations.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Start checking the definition itself, without instantiating its parameters.
    ///
    /// # Panics
    /// Panics if the signature contains inference variables or error holes.
    #[must_use]
    pub fn for_function(signature: &Signature) -> Self {
        signature.validate();
        Self {
            return_type: Some(signature.result.clone()),
            ..Self::new()
        }
    }

    /// Check a return at its source position, using ordinary equality.
    /// The operand is borrowed; the requirement origin is retained by the session.
    ///
    /// # Panics
    /// Panics unless created with `for_function`, or if a type belongs to another body.
    pub fn check_return(&mut self, value: &Ty, origin: Origin) -> Outcome {
        self.equal(
            &self
                .return_type
                .clone()
                .expect("function signature required for returns"),
            value,
            origin,
        )
    }

    /// Allocate an inference hole whose annotation site is this definition.
    pub fn fresh(&mut self, origin: Origin) -> Ty {
        let owner = self.origins.push(origin);
        let id = self.variables.push(Variable {
            parameter: None,
            binding: None,
            provenance: Provenance::default(),
            owner,
            dependencies: Vec::new(),
        });
        Ty::Var(id)
    }

    /// Allocate a result hole owned by the same definition as an unresolved input.
    pub(crate) fn fresh_dependent(&mut self, input: &Ty, fallback: Origin) -> Ty {
        let ty = self.fresh(fallback);
        let Ty::Var(created) = ty else { unreachable!() };
        if let Ty::Var(owner) = self.resolve(input, &mut Provenance::default()) {
            self.variables[created].owner = self.variables[*owner].owner;
        }
        Ty::Var(created)
    }

    /// Allocates a fresh use-site variable associated with one declared binder.
    pub(crate) fn fresh_parameter(&mut self, parameter: TypeParameterId, origin: Origin) -> Ty {
        let ty = self.fresh(origin);
        let Ty::Var(id) = ty else { unreachable!() };
        self.variables[id].parameter = Some((self.variables[id].owner, parameter));
        ty
    }

    /// Represent unavailable information caused by an already recorded external
    /// error. The caller retains that diagnostic; this session only references it.
    pub fn import_error(&mut self, cause: DiagnosticId, origin: Origin) -> Ty {
        self.external_errors.insert(cause);
        let Ty::Var(variable) = self.fresh(origin) else {
            unreachable!()
        };
        self.variables[variable].dependencies.push(cause);
        Ty::Unknown(Unknown {
            parameter: None,
            variable,
            causes: vec![cause],
        })
    }

    /// Include an expression in the final type table.
    ///
    /// # Panics
    /// Panics if the type contains variables or error holes from another body.
    pub fn record_expression(&mut self, expression: ExprId, ty: Ty) {
        self.validate(&ty);
        self.non_completing.remove(&expression);
        self.expressions.insert(expression, ty);
    }

    /// Record a normal value or an expression with no normal completion.
    ///
    /// # Panics
    /// Panics if the value type belongs to another body.
    pub fn record_completion(&mut self, expression: ExprId, completion: Completion) {
        match completion {
            Completion::UnreachableValue(Ty::Never) => {
                self.expressions.insert(expression, Ty::Never);
                self.non_completing.insert(expression);
            }
            Completion::Value(ty) => self.record_expression(expression, ty),
            Completion::NoNormalValue | Completion::UnreachableValue(_) => {
                self.expressions.remove(&expression);
                self.non_completing.insert(expression);
            }
        }
    }

    /// The producer checks branch bodies first; this emits only their join equalities.
    /// Dead syntactic tails contribute type equalities but not normal completion.
    /// A missing else fixes the result to unit.
    /// Branch origins are retained; the enclosing origin is borrowed.
    ///
    /// # Panics
    /// Panics if an input type belongs to another body.
    pub fn if_expression(
        &mut self,
        mut condition: Argument,
        then: Branch,
        otherwise: Option<Branch>,
        origin: &Origin,
    ) -> Completion {
        condition.origin.kind = OriginKind::Condition;
        self.equal(&Ty::Bool, &condition.ty, condition.origin);
        let implicit_else = otherwise.is_none();
        let branches: Vec<_> = std::iter::once(then).chain(otherwise).collect();
        let completes = implicit_else || branches.iter().any(|b| b.completion.completes_normally());
        let mut result = implicit_else.then_some(Ty::Unit);
        for (index, branch) in branches.into_iter().enumerate() {
            if branch.completion.completes_normally()
                && let Some(value) = branch.completion.type_for_check()
            {
                let expected = result.get_or_insert_with(|| self.fresh(origin.clone()));
                let mut source = branch.origin;
                source.kind = OriginKind::branch_result(origin.expression, index, implicit_else);
                self.compatible(expected, value, source);
            }
        }
        let completion = if completes {
            Completion::Value(result.expect("a completing branch establishes a type"))
        } else {
            Completion::UnreachableValue(Ty::Never)
        };
        self.record_completion(origin.expression, completion.clone());
        completion
    }

    /// Register a monomorphic local and include it in the binding type table.
    ///
    /// # Panics
    /// Panics if the type belongs to another body.
    pub fn bind_symbol(&mut self, symbol: SymbolId, ty: Ty) {
        self.validate(&ty);
        self.bindings.insert(symbol, ty);
    }

    /// Register an available function signature; its body need not be checked.
    ///
    /// ```compile_fail
    /// use compose_resolve::SymbolId;
    /// use compose_types::{Signature, Ty, TypeResolver};
    /// let mut resolver = TypeResolver::new();
    /// resolver.declare(
    ///     SymbolId::new(1).unwrap(),
    ///     Signature::new(vec![], vec![], Ty::Int),
    /// );
    /// ```
    ///
    /// # Panics
    /// Panics if the signature contains inference variables or error holes.
    pub fn declare(&mut self, symbol: FunctionId, signature: Signature) {
        signature.validate();
        self.signatures.insert(symbol, signature);
    }

    /// Reference a resolved declaration or a monomorphic local binding.
    /// Generic declarations receive fresh parameters on each reference.
    /// The origin is borrowed and copied only when it owns fresh inference holes.
    ///
    /// # Panics
    /// Panics if the resolved symbol was not registered.
    pub fn reference(&mut self, symbol: SymbolId, origin: &Origin) -> Ty {
        let ty = if let Some(local) = self.bindings.get(&symbol) {
            local.clone()
        } else {
            let symbol = FunctionId::from_symbol(symbol);
            let type_parameters = self
                .signatures
                .get(&symbol)
                .expect("resolved signature must be registered")
                .type_parameters
                .clone();
            let substitutions: BTreeMap<_, _> = type_parameters
                .iter()
                .map(|p| (*p, self.fresh_parameter(*p, origin.clone())))
                .collect();
            let signature = &self.signatures[&symbol];
            Ty::function_with_parameters(
                signature
                    .parameters
                    .iter()
                    .map(|parameter| {
                        parameter.map_type(Self::instantiate(&parameter.ty, &substitutions))
                    })
                    .collect(),
                Self::instantiate(&signature.result, &substitutions),
            )
        };
        self.record_expression(origin.expression, ty.clone());
        ty
    }

    /// Substitutes rigid declaration parameters without touching inference variables.
    fn instantiate(ty: &Ty, substitutions: &BTreeMap<TypeParameterId, Ty>) -> Ty {
        match ty {
            Ty::Param(id) => substitutions.get(id).cloned().unwrap_or_else(|| ty.clone()),
            Ty::App(name, args) => Ty::App(
                name.clone(),
                args.iter()
                    .map(|t| Self::instantiate(t, substitutions))
                    .collect(),
            ),
            Ty::Fn(parameters, result) => Ty::function_with_parameters(
                parameters
                    .iter()
                    .map(|parameter| {
                        parameter.map_type(Self::instantiate(&parameter.ty, substitutions))
                    })
                    .collect(),
                Self::instantiate(result, substitutions),
            ),
            _ => ty.clone(),
        }
    }

    /// Check each argument separately, preserving the declared return type.
    /// Borrows the callee and arguments; records copies of the required origins.
    ///
    /// # Panics
    /// Panics if an input type belongs to another body.
    pub fn call(&mut self, callee: &Ty, arguments: &[Argument], origin: &Origin) -> Ty {
        self.validate(callee);
        for argument in arguments {
            self.validate(&argument.ty);
        }
        let mut provenance = Provenance::default();
        let (parameters, result) =
            match self.callable_signature(callee, arguments, origin, &mut provenance) {
                CallableResolution::Callable { parameters, result } => (parameters, result),
                CallableResolution::Unavailable(result) => {
                    self.record_expression(origin.expression, result.clone());
                    return result;
                }
            };
        self.check_call_arguments(arguments, &parameters, &result, origin, &provenance);
        let result = self.carry_provenance(result, provenance.component(TypePath::Return), origin);
        self.record_expression(origin.expression, result.clone());
        result
    }

    /// Resolves or infers the callable shape used to check one call expression.
    fn callable_signature(
        &mut self,
        callee: &Ty,
        arguments: &[Argument],
        origin: &Origin,
        provenance: &mut Provenance,
    ) -> CallableResolution {
        let (parameters, result) = match self.resolve(callee, provenance).clone() {
            Ty::Fn(parameters, result) => (parameters, *result),
            Ty::Var(_) => {
                let parameters: Vec<_> = arguments
                    .iter()
                    .map(|a| {
                        compose_typeinfo::FunctionParameter::positional(
                            self.fresh(a.origin.clone()),
                        )
                    })
                    .collect();
                let result = self.fresh(origin.clone());
                self.equal(
                    &Ty::function_with_parameters(parameters.clone(), result.clone()),
                    callee,
                    origin.clone(),
                );
                (parameters, result)
            }
            Ty::Unknown(unknown) => return CallableResolution::Unavailable(Ty::Unknown(unknown)),
            actual => {
                let result = self.not_callable(&actual, origin, provenance);
                return CallableResolution::Unavailable(result);
            }
        };
        CallableResolution::Callable { parameters, result }
    }

    /// Records a non-callable diagnostic and returns its dependent recovery type.
    fn not_callable(&mut self, actual: &Ty, origin: &Origin, provenance: &Provenance) -> Ty {
        let id = self.diagnostics.next_id();
        let actual = self.output(actual, Some(id));
        self.diagnostics.push(TypeDiagnostic {
            id,
            payload: DiagnosticPayload::NotCallable {
                actual: actual.clone(),
            },
            origin: origin.clone(),
            inference: provenance.establishment.map(|establishment| {
                Box::new(InferenceEvidence {
                    origin: self.origins[establishment].clone(),
                    inferred: actual.clone(),
                })
            }),
            path: Vec::new(),
        });
        let Ty::Var(variable) = self.fresh(origin.clone()) else {
            unreachable!()
        };
        self.variables[variable].dependencies.push(id);
        Ty::Unknown(Unknown {
            parameter: None,
            variable,
            causes: vec![id],
        })
    }

    /// Matches arguments to parameter slots and submits their type constraints.
    fn check_call_arguments(
        &mut self,
        arguments: &[Argument],
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        result: &Ty,
        origin: &Origin,
        provenance: &Provenance,
    ) {
        let names: Vec<_> = arguments
            .iter()
            .map(|argument| argument.name.clone())
            .collect();
        if let Ok(matched) = compose_typeinfo::semantic::match_arguments(parameters, &names) {
            for (argument, parameter_slot) in arguments.iter().zip(matched) {
                let expected = &parameters[parameter_slot.index()];
                let mut argument_origin = argument.origin.clone();
                argument_origin.call_site = origin.call_site;
                if self.head(&argument.ty) != Ty::Never
                    && self
                        .existential(&expected.ty, &argument.ty, argument_origin.clone())
                        .is_none()
                {
                    if matches!(self.head(&argument.ty), Ty::Fn(_, r) if self.head(&r) == Ty::Never)
                    {
                        self.compatible(&expected.ty, &argument.ty, argument_origin);
                    } else {
                        self.equal_with_provenance(
                            &expected.ty,
                            &argument.ty,
                            argument_origin,
                            provenance.component(TypePath::Parameter(parameter_slot)),
                        );
                    }
                }
            }
        } else {
            self.equal_with_provenance(
                &Ty::function_with_parameters(parameters.to_vec(), result.clone()),
                &Ty::function(
                    arguments.iter().map(|a| a.ty.clone()).collect(),
                    result.clone(),
                ),
                origin.clone(),
                provenance.clone(),
            );
        }
    }

    /// Resolve leading variables for member discovery without adding constraints.
    pub(crate) fn head(&self, ty: &Ty) -> Ty {
        self.resolve(ty, &mut Provenance::default()).clone()
    }

    /// Follows leading variable bindings while accumulating their provenance.
    fn resolve<'a>(&'a self, ty: &'a Ty, provenance: &mut Provenance) -> &'a Ty {
        match ty {
            Ty::Var(id) => {
                provenance.inherit(&self.variables[*id].provenance);
                self.variables[*id]
                    .binding
                    .as_ref()
                    .map_or(ty, |t| self.resolve(t, provenance))
            }
            _ => ty,
        }
    }

    /// Preserve facts when a projection (such as a function result) leaves its
    /// containing type. This adds no establishment or inference requirement.
    fn carry_provenance(&mut self, ty: Ty, provenance: Provenance, origin: &Origin) -> Ty {
        if provenance.establishment.is_none() && provenance.components.is_empty() {
            return ty;
        }
        let owner = self.origins.push(origin.clone());
        Ty::Var(self.variables.push(Variable {
            parameter: None,
            binding: Some(ty),
            provenance,
            owner,
            dependencies: Vec::new(),
        }))
    }

    /// Apply one atomic structural equality. Concrete failure rolls back its
    /// inference; blocked checks retain independent information and error causes.
    /// Types are borrowed; the source requirement is retained by the session.
    ///
    /// # Panics
    /// Panics if an input type belongs to another body.
    pub fn equal(&mut self, expected: &Ty, actual: &Ty, origin: Origin) -> Outcome {
        self.equal_with_provenance(expected, actual, origin, Provenance::default())
    }

    /// Directional value compatibility; bottom conversion never establishes equality.
    pub fn compatible(&mut self, expected: &Ty, actual: &Ty, origin: Origin) -> Outcome {
        let actual_head = self.head(actual);
        if actual_head == Ty::Never {
            return Outcome::Satisfied;
        }
        if self.existential(expected, actual, origin.clone()).is_some() {
            return Outcome::Satisfied;
        }
        if let (Ty::Fn(_, expected_result), Ty::Fn(parameters, actual_result)) =
            (self.head(expected), actual_head)
            && self.head(&actual_result) == Ty::Never
        {
            return self.equal(expected, &Ty::Fn(parameters, expected_result), origin);
        }
        self.equal(expected, actual, origin)
    }

    /// Attach the source of a known type without introducing an equality.
    /// Structural projections and aliases carry this evidence just like inferred facts.
    pub(crate) fn declared(&mut self, ty: Ty, origin: &Origin) -> Ty {
        self.validate(&ty);
        let current = self.origins.push(origin.clone());
        let provenance = self.establish(&ty, Provenance::default(), current);
        self.carry_provenance(ty, provenance, origin)
    }

    /// Runs an equality transaction with provenance inherited from a projection.
    fn equal_with_provenance(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        origin: Origin,
        provenance: Provenance,
    ) -> Outcome {
        self.validate(expected);
        self.validate(actual);
        let current = self.origins.push(origin.clone());
        let snapshot = self.variables.clone();
        let event_checkpoint = self.committed_bindings.len();
        match self.unify(
            expected,
            actual,
            current,
            provenance,
            Provenance::default(),
            Vec::new(),
        ) {
            Ok(outcome) => outcome,
            Err(conflict) => {
                // Freeze the comparison before rolling back tentative bindings.
                // Its path locates the conflict without discarding enclosing types.
                let id = self.diagnostics.next_id();
                let payload = match conflict.reason {
                    ConflictReason::Mismatch => DiagnosticPayload::Mismatch {
                        expected: self.output(expected, Some(id)),
                        actual: self.output(actual, Some(id)),
                    },
                    ConflictReason::InfiniteType => DiagnosticPayload::InfiniteType {
                        expected: self.output(&conflict.expected, Some(id)),
                        actual: self.output(&conflict.actual, Some(id)),
                    },
                    ConflictReason::Arity { expected, actual } => {
                        DiagnosticPayload::Arity { expected, actual }
                    }
                };
                let inference = conflict.establishment.map(|(origin, ty)| {
                    Box::new(InferenceEvidence {
                        origin: self.origins[origin].clone(),
                        inferred: self.output(&ty, Some(id)),
                    })
                });
                self.variables = snapshot;
                self.committed_bindings.truncate(event_checkpoint);
                self.diagnostics.push(TypeDiagnostic {
                    id,
                    payload,
                    origin,
                    inference,
                    path: conflict.path,
                });
                Outcome::Conflicting
            }
        }
    }

    /// Recursively unifies one pair and returns a conflict frozen at its leaf.
    fn unify(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        current: OriginId,
        mut expected_provenance: Provenance,
        mut actual_provenance: Provenance,
        path: Vec<TypePath>,
    ) -> Result<Outcome, Box<Conflict>> {
        let expected = self.resolve(expected, &mut expected_provenance).clone();
        let actual = self.resolve(actual, &mut actual_provenance).clone();
        let establishment = expected_provenance
            .establishment
            .filter(|id| *id != current)
            .map(|id| (id, expected.clone()))
            .or_else(|| {
                actual_provenance
                    .establishment
                    .filter(|id| *id != current)
                    .map(|id| (id, actual.clone()))
            });
        if expected == actual && !Self::contains_unknown(&expected) {
            return Ok(Outcome::Satisfied);
        }
        match (&expected, &actual) {
            (Ty::Unknown(unknown), ty) | (ty, Ty::Unknown(unknown)) => {
                self.depend_on(ty, &unknown.causes);
                Ok(Outcome::Blocked)
            }
            (Ty::Var(id), ty) | (ty, Ty::Var(id)) => {
                if self.occurs(*id, ty) {
                    return Err(Box::new(Conflict {
                        reason: ConflictReason::InfiniteType,
                        expected,
                        actual,
                        establishment,
                        path,
                    }));
                }
                let inherited = if matches!(expected, Ty::Var(_)) {
                    actual_provenance
                } else {
                    expected_provenance
                };
                Ok(self.bind_variable(*id, ty, inherited, current))
            }
            (Ty::App(an, a), Ty::App(bn, b)) if an == bn && a.len() == b.len() => self
                .unify_applications(
                    a,
                    b,
                    current,
                    &expected_provenance,
                    &actual_provenance,
                    &path,
                ),
            (Ty::Fn(a, ar), Ty::Fn(b, br)) if Self::function_parameters_match(a, b) => self
                .unify_functions(
                    a,
                    ar,
                    b,
                    br,
                    UnificationContext {
                        expected: &expected,
                        actual: &actual,
                        current,
                        expected_provenance: &expected_provenance,
                        actual_provenance: &actual_provenance,
                        establishment,
                        path,
                    },
                ),
            (Ty::Fn(a, _), Ty::Fn(b, _)) => Err(Box::new(Conflict {
                reason: if a.len() == b.len() {
                    ConflictReason::Mismatch
                } else {
                    ConflictReason::Arity {
                        expected: a.len(),
                        actual: b.len(),
                    }
                },
                expected,
                actual,
                establishment,
                path,
            })),
            _ => Err(Box::new(Conflict {
                reason: ConflictReason::Mismatch,
                expected,
                actual,
                establishment,
                path,
            })),
        }
    }

    /// Unifies corresponding nominal arguments while preserving their type paths.
    fn unify_applications(
        &mut self,
        expected: &[Ty],
        actual: &[Ty],
        current: OriginId,
        expected_provenance: &Provenance,
        actual_provenance: &Provenance,
        path: &[TypePath],
    ) -> Result<Outcome, Box<Conflict>> {
        let mut outcome = Outcome::Satisfied;
        for (index, (expected, actual)) in expected.iter().zip(actual).enumerate() {
            let step = TypePath::Argument(TypeArgumentSlot::from_index(index));
            let mut child = path.to_vec();
            child.push(step);
            if self.unify(
                expected,
                actual,
                current,
                expected_provenance.component(step),
                actual_provenance.component(step),
                child,
            )? == Outcome::Blocked
            {
                outcome = Outcome::Blocked;
            }
        }
        Ok(outcome)
    }

    /// Checks callable shape before recursively comparing parameter types.
    fn function_parameters_match(
        expected: &[compose_typeinfo::FunctionParameter<Ty>],
        actual: &[compose_typeinfo::FunctionParameter<Ty>],
    ) -> bool {
        expected.len() == actual.len()
            && expected.iter().all(|expected| {
                actual.iter().any(|actual| {
                    expected.mode == actual.mode
                        && (expected.mode != compose_typeinfo::ParameterMode::OptionalNamed
                            || expected.name == actual.name)
                })
            })
    }

    /// Unifies a shape-compatible function pair and its result component.
    fn unify_functions(
        &mut self,
        expected_parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        expected_result: &Ty,
        actual_parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        actual_result: &Ty,
        context: UnificationContext<'_>,
    ) -> Result<Outcome, Box<Conflict>> {
        let mut outcome = Outcome::Satisfied;
        for (index, expected_parameter) in expected_parameters.iter().enumerate() {
            let actual_parameter =
                if expected_parameter.mode == compose_typeinfo::ParameterMode::OptionalNamed {
                    actual_parameters
                        .iter()
                        .find(|actual| {
                            actual.mode == expected_parameter.mode
                                && actual.name == expected_parameter.name
                        })
                        .expect("matched named parameter")
                } else {
                    &actual_parameters[index]
                };
            if expected_parameter.mode != actual_parameter.mode {
                return Err(Box::new(Conflict {
                    reason: ConflictReason::Mismatch,
                    expected: context.expected.clone(),
                    actual: context.actual.clone(),
                    establishment: context.establishment,
                    path: context.path,
                }));
            }
            let parameter_slot = FunctionParameterSlot::from_index(index);
            let step = TypePath::Parameter(parameter_slot);
            let mut child = context.path.clone();
            child.push(step);
            if self.unify(
                &expected_parameter.ty,
                &actual_parameter.ty,
                context.current,
                context.expected_provenance.component(step),
                context.actual_provenance.component(step),
                child,
            )? == Outcome::Blocked
            {
                outcome = Outcome::Blocked;
            }
        }
        let mut child = context.path;
        child.push(TypePath::Return);
        if self.unify(
            expected_result,
            actual_result,
            context.current,
            context.expected_provenance.component(TypePath::Return),
            context.actual_provenance.component(TypePath::Return),
            child,
        )? == Outcome::Blocked
        {
            outcome = Outcome::Blocked;
        }
        Ok(outcome)
    }

    /// Bind a non-recursive variable, carrying ownership, facts and dependencies
    /// together so the equality's transaction can roll them back as one state.
    fn bind_variable(
        &mut self,
        id: TyVarId,
        ty: &Ty,
        inherited: Provenance,
        current: OriginId,
    ) -> Outcome {
        if let Ty::Var(target) = ty {
            self.variables[*target].parameter = self.variables[*target]
                .parameter
                .into_iter()
                .chain(self.variables[id].parameter)
                .min_by_key(|(origin, _)| *origin);
            self.variables[*target].owner =
                self.variables[*target].owner.min(self.variables[id].owner);
        }
        let provenance = self.establish(ty, inherited, current);
        let dependencies = self.variables[id].dependencies.clone();
        let blocked = Self::contains_unknown(ty);
        let learned = self.learn_structure(ty, current);
        self.depend_on(&learned, &dependencies);
        self.variables[id].binding = Some(learned);
        self.committed_bindings.push(id);
        self.variables[id].provenance = provenance;
        if blocked {
            Outcome::Blocked
        } else {
            Outcome::Satisfied
        }
    }

    /// Record only newly known components. Existing facts keep their original
    /// establishment; unresolved variables retain identity without an explanation.
    fn establish(&self, ty: &Ty, mut provenance: Provenance, current: OriginId) -> Provenance {
        let ty = self.resolve(ty, &mut provenance);
        if matches!(ty, Ty::Var(_) | Ty::Unknown(_)) {
            return Provenance::default();
        }
        provenance.establishment.get_or_insert(current);
        match ty {
            Ty::App(_, args) => {
                for (index, element) in args.iter().enumerate() {
                    let step = TypePath::Argument(TypeArgumentSlot::from_index(index));
                    let child = self.establish(element, provenance.component(step), current);
                    provenance.components.insert(step, child);
                }
            }
            Ty::Fn(parameters, result) => {
                for (index, parameter) in parameters.iter().enumerate() {
                    let path = TypePath::Parameter(FunctionParameterSlot::from_index(index));
                    let child = self.establish(&parameter.ty, provenance.component(path), current);
                    provenance.components.insert(path, child);
                }
                let child = self.establish(result, provenance.component(TypePath::Return), current);
                provenance.components.insert(TypePath::Return, child);
            }
            _ => {}
        }
        provenance
    }

    /// Reports whether a type contains a finalized or imported error hole.
    fn contains_unknown(ty: &Ty) -> bool {
        match ty {
            Ty::Unknown(_) => true,
            Ty::App(_, args) => args.iter().any(Self::contains_unknown),
            Ty::Fn(parameters, result) => {
                parameters
                    .iter()
                    .any(|parameter| Self::contains_unknown(&parameter.ty))
                    || Self::contains_unknown(result)
            }
            _ => false,
        }
    }

    /// Copies known structure while replacing terminal error holes with dependent slots.
    fn learn_structure(&mut self, ty: &Ty, current: OriginId) -> Ty {
        match ty {
            Ty::Unknown(unknown) => {
                let slot = self.fresh(self.origins[current].clone());
                self.depend_on(&slot, &unknown.causes);
                slot
            }
            Ty::App(name, args) => Ty::App(
                name.clone(),
                args.iter()
                    .map(|t| self.learn_structure(t, current))
                    .collect(),
            ),
            Ty::Fn(parameters, result) => Ty::function_with_parameters(
                parameters
                    .iter()
                    .map(|parameter| {
                        parameter.map_type(self.learn_structure(&parameter.ty, current))
                    })
                    .collect(),
                self.learn_structure(result, current),
            ),
            _ => ty.clone(),
        }
    }

    /// Propagates error causes to every unresolved leaf of a type.
    fn depend_on(&mut self, ty: &Ty, causes: &[DiagnosticId]) {
        match self.resolve(ty, &mut Provenance::default()).clone() {
            Ty::Var(id) => {
                let dependencies = &mut self.variables[id].dependencies;
                dependencies.extend(causes);
                dependencies.sort_unstable();
                dependencies.dedup();
            }
            Ty::App(_, args) => {
                for arg in &args {
                    self.depend_on(arg, causes);
                }
            }
            Ty::Fn(parameters, result) => {
                for parameter in &parameters {
                    self.depend_on(&parameter.ty, causes);
                }
                self.depend_on(&result, causes);
            }
            _ => {}
        }
    }

    /// Detects whether binding `variable` to `ty` would create a recursive type.
    fn occurs(&self, variable: TyVarId, ty: &Ty) -> bool {
        match self.resolve(ty, &mut Provenance::default()) {
            Ty::Var(id) => *id == variable,
            Ty::App(_, args) => args.iter().any(|t| self.occurs(variable, t)),
            Ty::Fn(parameters, result) => {
                parameters
                    .iter()
                    .any(|parameter| self.occurs(variable, &parameter.ty))
                    || self.occurs(variable, result)
            }
            _ => false,
        }
    }

    /// Projects a solver-owned type into portable output with no live variables.
    fn output(&self, ty: &Ty, fallback: Option<DiagnosticId>) -> Type {
        match self.resolve(ty, &mut Provenance::default()) {
            Ty::Int => Type::Int,
            Ty::Bool => Type::Bool,
            Ty::Unit => Type::Unit,
            Ty::Never => Type::Never,
            Ty::Param(id) => Type::Param(*id),
            Ty::Unknown(unknown) => Type::Unknown(unknown.clone()),
            Ty::App(name, args) => Type::App(
                name.clone(),
                args.iter().map(|t| self.output(t, fallback)).collect(),
            ),
            Ty::Str => Type::Str,
            Ty::Fn(parameters, result) => Type::Fn(
                parameters
                    .iter()
                    .map(|parameter| parameter.map_type(self.output(&parameter.ty, fallback)))
                    .collect(),
                Box::new(self.output(result, fallback)),
            ),
            Ty::Var(id) => Type::Unknown(self.unknowns.get(id).cloned().unwrap_or_else(|| {
                Unknown {
                    parameter: self.variables[*id]
                        .parameter
                        .map(|(_, parameter)| parameter),
                    variable: *id,
                    causes: vec![fallback.expect("unresolved type must have a diagnostic")],
                }
            })),
        }
    }

    /// Report unaccounted-for holes and freeze all recorded types, including
    /// partial types after errors. Consumes the session; no live variables escape.
    pub fn finish(mut self) -> TypingResult {
        self.finalize_unknowns();
        self.attach_inference_contexts();
        self.attach_annotation_suggestions();
        let interfaces = self.finalize_interfaces();
        TypingResult {
            normalized_calls: BTreeMap::new(),
            place_capabilities: BTreeMap::new(),
            captures: BTreeMap::new(),
            evidence: interfaces.evidence,
            instantiations: self
                .instantiations
                .iter()
                .map(|(expr, substitutions)| {
                    (
                        *expr,
                        substitutions
                            .iter()
                            .map(|(id, ty)| (*id, self.output(ty, None)))
                            .collect(),
                    )
                })
                .collect(),
            coercions: interfaces.coercions,
            expression_types: self
                .expressions
                .iter()
                .map(|(id, ty)| (*id, self.output(ty, None)))
                .collect(),
            binding_types: self
                .bindings
                .iter()
                .map(|(id, ty)| (*id, self.output(ty, None)))
                .collect(),
            non_completing: self.non_completing,
            diagnostics: self.diagnostics,
            external_errors: self.external_errors,
        }
    }

    /// Groups unresolved variables by annotation owner and assigns diagnostic causes.
    fn finalize_unknowns(&mut self) {
        let mut groups: Vec<IncompleteDefinition> = Vec::new();
        for (id, variable) in self.variables.iter() {
            if variable.binding.is_some() {
                continue;
            }
            if !variable.dependencies.is_empty() {
                self.unknowns.insert(
                    id,
                    Unknown {
                        variable: id,
                        parameter: variable.parameter.map(|(_, parameter)| parameter),
                        causes: variable.dependencies.clone(),
                    },
                );
                continue;
            }
            if let Some(group) = groups
                .iter_mut()
                .find(|group| self.origins[group.origin] == self.origins[variable.owner])
            {
                group.origin = group.origin.min(variable.owner);
                group.variables.push(id);
            } else {
                groups.push(IncompleteDefinition {
                    origin: variable.owner,
                    variables: vec![id],
                });
            }
        }
        groups.sort_by_key(|group| group.origin);
        for group in groups {
            let id = self.diagnostics.next_id();
            self.diagnostics.push(TypeDiagnostic {
                id,
                payload: DiagnosticPayload::CannotInfer {
                    holes: group.variables.len(),
                    inferred: None,
                    annotation: None,
                },
                origin: self.origins[group.origin].clone(),
                inference: None,
                path: Vec::new(),
            });
            for slot in group.variables {
                self.unknowns.insert(
                    slot,
                    Unknown {
                        variable: slot,
                        parameter: self.variables[slot]
                            .parameter
                            .map(|(_, parameter)| parameter),
                        causes: vec![id],
                    },
                );
            }
        }
    }

    /// Freezes the enclosing inferred type for each missing-type diagnostic.
    fn attach_inference_contexts(&mut self) {
        // Freeze annotation contexts only after every hole has its own cause.
        // Otherwise a different definition's unresolved component could be
        // incorrectly attributed to the diagnostic currently being emitted.
        let contexts: Vec<_> = self
            .diagnostics
            .iter()
            .filter_map(|diagnostic| {
                if matches!(diagnostic.payload, DiagnosticPayload::CannotInfer { .. }) {
                    self.expressions
                        .get(&diagnostic.origin.expression)
                        .map(|ty| (diagnostic.id, self.output(ty, None)))
                } else {
                    None
                }
            })
            .collect();
        for (id, ty) in contexts {
            self.diagnostics.set_inference_context(id, ty);
        }
    }

    /// Selects annotation sites that cover exactly one diagnostic's unresolved holes.
    fn attach_annotation_suggestions(&mut self) {
        let sites: Vec<_> = self
            .annotation_sites
            .iter()
            .map(|(site, ty)| (site, self.output(ty, None)))
            .collect();
        let suggestions: Vec<_> = self
            .diagnostics
            .iter()
            .filter_map(|diagnostic| {
                let DiagnosticPayload::CannotInfer { holes, .. } = &diagnostic.payload else {
                    return None;
                };
                sites.iter().find_map(|(site, ty)| {
                    let missing: BTreeSet<_> = ty
                        .unknown_paths(|u| u.causes.contains(&diagnostic.id))
                        .iter()
                        .filter_map(|path| match ty.at_path(path) {
                            Some(Type::Unknown(unknown)) => Some(unknown.variable),
                            _ => None,
                        })
                        .collect();
                    (missing.len() == *holes).then(|| {
                        (
                            diagnostic.id,
                            crate::AnnotationSuggestion {
                                site: (*site).clone(),
                                ty: ty.clone(),
                            },
                        )
                    })
                })
            })
            .collect();
        for (id, suggestion) in suggestions {
            self.diagnostics.set_annotation_suggestion(id, suggestion);
        }
    }

    /// Resolves deferred evidence and records missing-implementation diagnostics.
    fn finalize_interfaces(&mut self) -> FinalizedInterfaces {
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
                let implementation = checked.implementation();
                evidence
                    .entry(obligation.origin.expression)
                    .or_default()
                    .push(checked);
                if obligation.use_site == ObligationUse::Conversion {
                    let Ty::App(name, _) = self.head(&obligation.goal.interface) else {
                        unreachable!("interface application")
                    };
                    coercions.insert(
                        obligation.origin.expression,
                        (
                            self.output(&obligation.goal.target, None),
                            name,
                            implementation,
                        ),
                    );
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

    /// Verifies recursively that all solver-owned leaves belong to this session.
    fn validate(&self, ty: &Ty) {
        match ty {
            Ty::Var(id) => self.variables.validate(*id),
            Ty::Unknown(unknown) => self.variables.validate(unknown.variable),
            Ty::App(_, args) => {
                for arg in args {
                    self.validate(arg);
                }
            }
            Ty::Fn(parameters, result) => {
                for parameter in parameters {
                    self.validate(&parameter.ty);
                }
                self.validate(result);
            }
            _ => {}
        }
    }
}
