//! AST-independent equality solving, inference, provenance, and finalization.
//!
//! Callers submit semantic operations in source order. Each equality is atomic:
//! failure rolls back facts learned by that equality while retaining prior facts.
//! Finalization removes all live inference variables from returned types.

use crate::model::SignatureValidity;
use crate::storage::OriginId;
use crate::{
    Argument, Branch, Completion, DiagnosticId, DiagnosticPayload, Diagnostics, InferenceEvidence,
    Origin, OriginKind, Outcome, Signature, Ty, TyVarId, Type, TypeDiagnostic, TypePath,
};
use compose_resolve::{ExprId, SymbolId};
use compose_typeinfo::{
    EvidenceParameterSlot, FunctionId, FunctionParameterSlot, ImplementationId, TypeArgumentSlot,
    TypeParameterId,
};
use std::collections::{BTreeMap, BTreeSet};

mod inference;
mod interfaces;
mod projections;

use inference::InferenceState;
use interfaces::EvidenceState;
pub(crate) use interfaces::{DeclaredBound, InterfaceEnvironment, InterfaceRequirement};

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
    /// Origin of the equality currently being attempted.
    current: OriginId,
    /// Establishments known for components of `expected`.
    expected_provenance: &'a Provenance,
    /// Establishments known for components of `actual`.
    actual_provenance: &'a Provenance,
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
///
/// Read access preserves the joins between types and checked operations.
///
/// ```
/// fn inspect(body: &compose_types::TypingResult) {
///     let _ = body.expression_types().len();
///     let _ = body.evidence().len();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(body: &mut compose_types::TypingResult) {
///     body.expression_types().clear();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(body: &mut compose_types::TypingResult) {
///     body.evidence().clear();
/// }
/// ```
#[derive(Debug)]
#[must_use]
pub struct TypingResult {
    /// Frozen inference output; no live solver identities escape.
    types: BodyTypes,
    /// Checked operations and syntax-derived storage and environment facts.
    operations: BodyOperations,
    /// Errors emitted by this body.
    diagnostics: Diagnostics,
    /// Earlier-stage errors retained by their owning file session.
    external_errors: BTreeSet<DiagnosticId>,
}

/// Final expression, binding, and instantiation types from one inference session.
#[derive(Debug)]
struct BodyTypes {
    /// Callable-use substitutions keyed by the instantiation requirement identity.
    instantiations: BTreeMap<ExprId, BTreeMap<TypeParameterId, Type>>,
    /// Finalized types for expressions with a value available to checking.
    expression_types: BTreeMap<ExprId, Type>,
    /// Monomorphic local and capture types in resolved binding identity order.
    binding_types: BTreeMap<SymbolId, Type>,
    /// Expressions that cannot supply a normal value, including unreachable uses.
    non_completing: BTreeSet<ExprId>,
}

/// Operation decisions tied to the same frozen expression and binding types.
#[derive(Debug)]
struct BodyOperations {
    /// Callees, receiver uses, and declaration-ordered argument slots.
    normalized_calls: BTreeMap<ExprId, crate::NormalizedCall>,
    /// Addressable source uses and the writes their bindings permit.
    place_capabilities: BTreeMap<ExprId, crate::PlaceCapability>,
    /// Typed environment slots in each lambda's capture order.
    captures: BTreeMap<ExprId, Vec<crate::TypedCapture>>,
    /// Complete proofs for interface requirements, including template substitutions.
    evidence: BTreeMap<ExprId, Vec<CheckedEvidence>>,
    /// Complete conversion proofs, distinct from callable-bound requirements.
    coercions: BTreeMap<ExprId, CheckedCoercion>,
}

/// A concrete-to-interface conversion with its selected construction proof.
#[derive(Debug, Clone)]
pub struct CheckedCoercion {
    /// Proof of the source type's applied interface relationship.
    evidence: CheckedEvidence,
}

impl CheckedCoercion {
    /// Retains a dynamic proof whose source requires existential packing.
    fn new(evidence: CheckedEvidence) -> Self {
        assert_eq!(evidence.mode, compose_typeinfo::EvidenceMode::Dynamic);
        assert_ne!(evidence.target, evidence.interface);
        assert!(matches!(evidence.interface, Type::App(_, _)));
        Self { evidence }
    }

    /// Returns the producer type before existential packing.
    #[must_use]
    pub const fn source(&self) -> &Type {
        &self.evidence.target
    }

    /// Returns the applied interface type produced by packing.
    #[must_use]
    pub const fn interface(&self) -> &Type {
        &self.evidence.interface
    }

    /// Returns the complete witness needed to pack the producer.
    #[must_use]
    pub const fn evidence(&self) -> &CheckedEvidence {
        &self.evidence
    }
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
        /// Finalized substitutions selected while matching the implementation template.
        type_arguments: Vec<(TypeParameterId, Type)>,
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
        /// Template substitutions retained so lowering never repeats proof matching.
        substitutions: BTreeMap<TypeParameterId, Ty>,
    },
}

impl TypingResult {
    /// Returns normalized calls from this completed body without allowing mutation.
    #[must_use]
    pub const fn normalized_calls(&self) -> &BTreeMap<ExprId, crate::NormalizedCall> {
        &self.operations.normalized_calls
    }

    /// Returns place capabilities from this completed body without allowing mutation.
    #[must_use]
    pub const fn place_capabilities(&self) -> &BTreeMap<ExprId, crate::PlaceCapability> {
        &self.operations.place_capabilities
    }

    /// Returns captures from this completed body without allowing mutation.
    #[must_use]
    pub const fn captures(&self) -> &BTreeMap<ExprId, Vec<crate::TypedCapture>> {
        &self.operations.captures
    }

    /// Returns instantiations from this completed body without allowing mutation.
    #[must_use]
    pub const fn instantiations(&self) -> &BTreeMap<ExprId, BTreeMap<TypeParameterId, Type>> {
        &self.types.instantiations
    }

    /// Returns evidence from this completed body without allowing mutation.
    #[must_use]
    pub const fn evidence(&self) -> &BTreeMap<ExprId, Vec<CheckedEvidence>> {
        &self.operations.evidence
    }

    /// Returns coercions from this completed body without allowing mutation.
    #[must_use]
    pub const fn coercions(&self) -> &BTreeMap<ExprId, CheckedCoercion> {
        &self.operations.coercions
    }

    /// Returns expression types from this completed body without allowing mutation.
    #[must_use]
    pub const fn expression_types(&self) -> &BTreeMap<ExprId, Type> {
        &self.types.expression_types
    }

    /// Returns binding types from this completed body without allowing mutation.
    #[must_use]
    pub const fn binding_types(&self) -> &BTreeMap<SymbolId, Type> {
        &self.types.binding_types
    }

    /// Returns non completing from this completed body without allowing mutation.
    #[must_use]
    pub const fn non_completing(&self) -> &BTreeSet<ExprId> {
        &self.types.non_completing
    }

    /// Returns diagnostics from this completed body without allowing mutation.
    #[must_use]
    pub const fn diagnostics(&self) -> &Diagnostics {
        &self.diagnostics
    }

    /// Returns external errors from this completed body without allowing mutation.
    #[must_use]
    pub const fn external_errors(&self) -> &BTreeSet<DiagnosticId> {
        &self.external_errors
    }
    /// Attaches syntax-derived facts to the inference result they describe.
    pub(crate) fn with_body_facts(
        mut self,
        normalized_calls: BTreeMap<ExprId, crate::NormalizedCall>,
        place_capabilities: BTreeMap<ExprId, crate::PlaceCapability>,
        captures: BTreeMap<ExprId, Vec<crate::TypedCapture>>,
    ) -> Self {
        assert!(
            normalized_calls
                .keys()
                .chain(place_capabilities.keys())
                .chain(captures.keys())
                .all(|id| self.types.expression_types.contains_key(id)
                    || self.types.non_completing.contains(id)),
            "body facts must refer to recorded expressions"
        );
        assert!(
            captures.values().flatten().all(|capture| self
                .types
                .binding_types
                .get(&capture.binding)
                == Some(&capture.ty)),
            "capture types must agree with their binding types"
        );
        self.operations.normalized_calls = normalized_calls;
        self.operations.place_capabilities = place_capabilities;
        self.operations.captures = captures;
        self
    }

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
    /// Earliest source requirement that established this exact component.
    establishment: Option<OriginId>,
    /// Provenance for structural children keyed by their route from this component.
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
    coercions: BTreeMap<ExprId, CheckedCoercion>,
}

/// One body, with requirements submitted in semantic source order.
///
/// Types containing inference variables or error holes belong exclusively to
/// the session that created them. Passing one to another session is API misuse
/// and panics; ordinary source type errors produce structured diagnostics.
pub struct TypeResolver {
    /// Declaration context used by interface application and evidence search.
    interfaces: std::sync::Arc<InterfaceEnvironment>,
    /// Body-local evidence assumptions and deferred obligations.
    evidence: EvidenceState,
    /// Deferred associated type projections and declared equalities.
    projections: projections::ProjectionState,
    /// Body-owned substitutions chosen for each generic callable use.
    instantiations: BTreeMap<ExprId, BTreeMap<TypeParameterId, Ty>>,
    /// Transactional variables, origins, and finalized unresolved leaves.
    inference: InferenceState,
    /// Types registered for later projection into the expression table.
    expressions: BTreeMap<ExprId, Ty>,
    /// Failures are retained even when inference from their equality rolls back.
    diagnostics: Diagnostics,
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
}

impl Default for TypeResolver {
    fn default() -> Self {
        Self::with_environment(std::sync::Arc::default())
    }
}

impl TypeResolver {
    /// `with_environment` creates an isolated session with interface contracts fixed for its lifetime.
    pub(crate) fn with_environment(environment: std::sync::Arc<InterfaceEnvironment>) -> Self {
        Self {
            interfaces: environment,
            evidence: EvidenceState::default(),
            projections: projections::ProjectionState::default(),
            instantiations: BTreeMap::new(),
            inference: InferenceState::new(),
            diagnostics: Diagnostics::new(),
            expressions: BTreeMap::new(),
            bindings: BTreeMap::new(),
            signatures: BTreeMap::new(),
            return_type: None,
            non_completing: BTreeSet::new(),
            external_errors: BTreeSet::new(),
            annotation_sites: Vec::new(),
        }
    }

    /// Records the concrete binder substitutions chosen for one callable use.
    pub(crate) fn record_instantiation(
        &mut self,
        expression: ExprId,
        substitutions: BTreeMap<TypeParameterId, Ty>,
    ) {
        self.instantiations.insert(expression, substitutions);
    }

    /// Records a source location that may explain unresolved variables at finalization.
    pub(crate) fn record_annotation_site(&mut self, site: crate::AnnotationSite, ty: Ty) {
        self.annotation_sites.push((site, ty));
    }

    /// Drains distinct variables whose bindings committed since the previous call.
    pub(crate) fn take_committed_bindings(&mut self) -> Vec<TyVarId> {
        self.inference.take_committed_bindings()
    }

    /// `new` creates an empty body session without interface declarations.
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
                source.kind = OriginKind::branch_result(
                    origin.expression,
                    crate::ConditionalBranchSlot::from_index(index),
                    implicit_else,
                );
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

    /// Report unaccounted-for holes and freeze all recorded types, including
    /// partial types after errors. Consumes the session; no live variables escape.
    pub fn finish(mut self) -> TypingResult {
        self.settle_projections();
        self.finalize_unknowns();
        self.attach_inference_contexts();
        self.attach_annotation_suggestions();
        let interfaces = self.finalize_interfaces();
        TypingResult {
            operations: BodyOperations {
                normalized_calls: BTreeMap::new(),
                place_capabilities: BTreeMap::new(),
                captures: BTreeMap::new(),
                evidence: interfaces.evidence,
                coercions: interfaces.coercions,
            },
            types: BodyTypes {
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
            },
            diagnostics: self.diagnostics,
            external_errors: self.external_errors,
        }
    }
}
