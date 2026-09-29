use crate::model::SignatureValidity;
use crate::storage::{IdStore, OriginId, SessionId};
use crate::{
    Argument, Branch, Completion, DiagnosticId, DiagnosticPayload, Diagnostics, InferenceEvidence,
    Origin, OriginKind, Outcome, Signature, Ty, TyVarId, Type, TypeDiagnostic, TypePath, Unknown,
};
use compose_resolve::{ExprId, SymbolId};
use std::collections::{BTreeMap, BTreeSet};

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
    Mismatch,
    InfiniteType,
    Arity { expected: usize, actual: usize },
}

/// Final type information and diagnostics for one body, including partial results.
#[derive(Debug)]
#[must_use]
pub struct TypingResult {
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
    fn component(&self, path: TypePath) -> Self {
        self.components.get(&path).cloned().unwrap_or_default()
    }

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
    parameter: Option<(OriginId, SymbolId)>,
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

/// One body, with requirements submitted in semantic source order.
///
/// Types containing inference variables or error holes belong exclusively to
/// the session that created them. Passing one to another session is API misuse
/// and panics; ordinary source type errors produce structured diagnostics.
pub struct TypeResolver {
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
    signatures: BTreeMap<SymbolId, Signature>,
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
        let session = SessionId::default();
        Self {
            variables: IdStore::new(session),
            origins: IdStore::new(session),
            diagnostics: Diagnostics::new(session),
            expressions: BTreeMap::new(),
            unknowns: BTreeMap::new(),
            bindings: BTreeMap::new(),
            signatures: BTreeMap::new(),
            return_type: None,
            non_completing: BTreeSet::new(),
            external_errors: BTreeSet::new(),
            annotation_sites: Vec::new(),
        }
    }
}

impl TypeResolver {
    pub(crate) fn record_annotation_site(&mut self, site: crate::AnnotationSite, ty: Ty) {
        self.annotation_sites.push((site, ty));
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

    pub(crate) fn fresh_parameter(&mut self, parameter: SymbolId, origin: Origin) -> Ty {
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
        let completes = implicit_else
            || branches
                .iter()
                .any(|b| b.completion.completes_normally());
        let mut result = implicit_else.then_some(Ty::Unit);
        for (index, branch) in branches.into_iter().enumerate() {
            if let Some(value) = branch.completion.type_for_check() {
                let expected = result.get_or_insert_with(|| self.fresh(origin.clone()));
                let mut source = branch.origin;
                source.kind = OriginKind::BranchResult {
                    conditional: origin.expression,
                    index,
                    implicit_else,
                };
                self.equal(expected, value, source);
            }
        }
        let completion = if completes {
            Completion::Value(result.expect("a completing branch establishes a type"))
        } else if let Some(result) = result {
            Completion::UnreachableValue(result)
        } else {
            Completion::NoNormalValue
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
    /// # Panics
    /// Panics if the signature contains inference variables or error holes.
    pub fn declare(&mut self, symbol: SymbolId, signature: Signature) {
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
                        compose_typeinfo::FunctionParameter::new(
                            parameter.name.clone(),
                            parameter.mutable,
                            Self::instantiate(&parameter.ty, &substitutions),
                        )
                    })
                    .collect(),
                Self::instantiate(&signature.result, &substitutions),
            )
        };
        self.record_expression(origin.expression, ty.clone());
        ty
    }

    fn instantiate(ty: &Ty, substitutions: &BTreeMap<SymbolId, Ty>) -> Ty {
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
                        compose_typeinfo::FunctionParameter::new(
                            parameter.name.clone(),
                            parameter.mutable,
                            Self::instantiate(&parameter.ty, substitutions),
                        )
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
        let resolved = self.resolve(callee, &mut provenance).clone();
        let (parameters, result) = match resolved {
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
            Ty::Unknown(unknown) => {
                let result = Ty::Unknown(unknown);
                self.record_expression(origin.expression, result.clone());
                return result;
            }
            actual => {
                let id = self.diagnostics.next_id();
                let actual = self.output(&actual, Some(id));
                self.diagnostics.push(TypeDiagnostic {
                    id,
                    payload: DiagnosticPayload::NotCallable {
                        actual: actual.clone(),
                    },
                    origin: origin.clone(),
                    inference: provenance.establishment.map(|i| {
                        Box::new(InferenceEvidence {
                            origin: self.origins[i].clone(),
                            inferred: actual.clone(),
                        })
                    }),
                    path: Vec::new(),
                });
                let Ty::Var(slot) = self.fresh(origin.clone()) else {
                    unreachable!()
                };
                self.variables[slot].dependencies.push(id);
                let result = Ty::Unknown(Unknown {
                    parameter: None,
                    variable: slot,
                    causes: vec![id],
                });
                self.record_expression(origin.expression, result.clone());
                return result;
            }
        };
        if parameters.len() == arguments.len() {
            for (index, (expected, argument)) in parameters.iter().zip(arguments).enumerate() {
                let mut argument_origin = argument.origin.clone();
                argument_origin.call_site = origin.call_site;
                self.equal_with_provenance(
                    &expected.ty,
                    &argument.ty,
                    argument_origin,
                    provenance.component(TypePath::Parameter(index)),
                );
            }
        } else {
            self.equal_with_provenance(
                &Ty::function_with_parameters(parameters, result.clone()),
                &Ty::function(
                    arguments.iter().map(|a| a.ty.clone()).collect(),
                    result.clone(),
                ),
                origin.clone(),
                provenance.clone(),
            );
        }
        let result = self.carry_provenance(result, provenance.component(TypePath::Return), origin);
        self.record_expression(origin.expression, result.clone());
        result
    }

    /// Resolve leading variables for member discovery without adding constraints.
    pub(crate) fn head(&self, ty: &Ty) -> Ty {
        self.resolve(ty, &mut Provenance::default()).clone()
    }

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

    /// Attach the source of a known type without introducing an equality.
    /// Structural projections and aliases carry this evidence just like inferred facts.
    pub(crate) fn declared(&mut self, ty: Ty, origin: Origin) -> Ty {
        self.validate(&ty);
        let current = self.origins.push(origin.clone());
        let provenance = self.establish(&ty, Provenance::default(), current);
        self.carry_provenance(ty, provenance, &origin)
    }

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
            (Ty::App(an, a), Ty::App(bn, b)) if an == bn && a.len() == b.len() => {
                let mut outcome = Outcome::Satisfied;
                for (index, (a, b)) in a.iter().zip(b).enumerate() {
                    let step = TypePath::Argument(index);
                    let mut child = path.clone();
                    child.push(step);
                    if self.unify(
                        a,
                        b,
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
            (Ty::Fn(a, ar), Ty::Fn(b, br)) if a.len() == b.len() => {
                let mut outcome = Outcome::Satisfied;
                for (index, (a, b)) in a.iter().zip(b).enumerate() {
                    let mut child = path.clone();
                    child.push(TypePath::Parameter(index));
                    if a.mutable != b.mutable {
                        return Err(Box::new(Conflict {
                            reason: ConflictReason::Mismatch,
                            expected,
                            actual,
                            establishment,
                            path: child,
                        }));
                    }
                    if self.unify(
                        &a.ty,
                        &b.ty,
                        current,
                        expected_provenance.component(TypePath::Parameter(index)),
                        actual_provenance.component(TypePath::Parameter(index)),
                        child,
                    )? == Outcome::Blocked
                    {
                        outcome = Outcome::Blocked;
                    }
                }
                let mut child = path;
                child.push(TypePath::Return);
                if self.unify(
                    ar,
                    br,
                    current,
                    expected_provenance.component(TypePath::Return),
                    actual_provenance.component(TypePath::Return),
                    child,
                )? == Outcome::Blocked
                {
                    outcome = Outcome::Blocked;
                }
                Ok(outcome)
            }
            (Ty::Fn(a, _), Ty::Fn(b, _)) => Err(Box::new(Conflict {
                reason: ConflictReason::Arity {
                    expected: a.len(),
                    actual: b.len(),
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
                    let step = TypePath::Argument(index);
                    let child = self.establish(element, provenance.component(step), current);
                    provenance.components.insert(step, child);
                }
            }
            Ty::Fn(parameters, result) => {
                for (index, parameter) in parameters.iter().enumerate() {
                    let path = TypePath::Parameter(index);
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

    // Learn available shape without copying terminal error holes into a new slot.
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
                        compose_typeinfo::FunctionParameter::new(
                            parameter.name.clone(),
                            parameter.mutable,
                            self.learn_structure(&parameter.ty, current),
                        )
                    })
                    .collect(),
                self.learn_structure(result, current),
            ),
            _ => ty.clone(),
        }
    }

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

    fn output(&self, ty: &Ty, fallback: Option<DiagnosticId>) -> Type {
        match self.resolve(ty, &mut Provenance::default()) {
            Ty::Int => Type::Int,
            Ty::Bool => Type::Bool,
            Ty::Unit => Type::Unit,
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
                    .map(|parameter| {
                        compose_typeinfo::FunctionParameter::new(
                            parameter.name.clone(),
                            parameter.mutable,
                            self.output(&parameter.ty, fallback),
                        )
                    })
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
        // Group independently missing holes by their earliest source definition.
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
        TypingResult {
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
