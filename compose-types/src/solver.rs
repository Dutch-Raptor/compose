use crate::storage::{IdStore, OriginId, SessionId};
use crate::{
    Argument, Branch, Completion, DiagnosticId, DiagnosticPayload, Diagnostics, Origin, OriginKind,
    Outcome, Signature, Ty, TyVarId, Type, TypeDiagnostic, TypePath, Unknown,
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
    /// Accepted earlier requirements that established the conflicting types.
    evidence: Vec<OriginId>,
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

/// One mutable inference node; a binding can point to another node or a structure.
#[derive(Clone)]
struct Variable {
    /// Accepted substitution, or `None` while the representative is unresolved.
    binding: Option<Ty>,
    /// Proof origins retained across alias merging and structural inference.
    evidence: Vec<OriginId>,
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
        }
    }
}

impl TypeResolver {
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
            binding: None,
            evidence: Vec::new(),
            owner,
            dependencies: Vec::new(),
        });
        Ty::Var(id)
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
            Completion::NoNormalValue => {
                self.expressions.remove(&expression);
                self.non_completing.insert(expression);
            }
        }
    }

    /// The producer checks branch bodies first; this emits only their join equalities.
    /// Returning arms contribute no equality. A missing else fixes the result to unit.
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
                .any(|b| matches!(b.completion, Completion::Value(_)));
        let completion = if completes {
            let result = if implicit_else {
                Ty::Unit
            } else {
                self.fresh(origin.clone())
            };
            for (index, branch) in branches.into_iter().enumerate() {
                if let Completion::Value(value) = branch.completion {
                    let mut source = branch.origin;
                    source.kind = OriginKind::BranchResult {
                        conditional: origin.expression,
                        index,
                        implicit_else,
                    };
                    self.equal(&result, &value, source);
                }
            }
            Completion::Value(result)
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
                .map(|p| (*p, self.fresh(origin.clone())))
                .collect();
            let signature = &self.signatures[&symbol];
            Ty::function(
                signature
                    .parameters
                    .iter()
                    .map(|parameter| Self::instantiate(parameter, &substitutions))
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
            Ty::Vec(element) => Ty::vector(Self::instantiate(element, substitutions)),
            Ty::Fn(parameters, result) => Ty::function(
                parameters
                    .iter()
                    .map(|p| Self::instantiate(p, substitutions))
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
        let mut evidence = Vec::new();
        let resolved = self.resolve(callee, &mut evidence).clone();
        evidence.sort_unstable();
        evidence.dedup();
        let (parameters, result) = match resolved {
            Ty::Fn(parameters, result) => (parameters, *result),
            Ty::Var(_) => {
                let parameters: Vec<_> = arguments
                    .iter()
                    .map(|a| self.fresh(a.origin.clone()))
                    .collect();
                let result = self.fresh(origin.clone());
                self.equal(
                    &Ty::function(parameters.clone(), result.clone()),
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
                    payload: DiagnosticPayload::NotCallable { actual },
                    origin: origin.clone(),
                    evidence: evidence.iter().map(|i| self.origins[*i].clone()).collect(),
                    path: Vec::new(),
                });
                let Ty::Var(slot) = self.fresh(origin.clone()) else {
                    unreachable!()
                };
                self.variables[slot].dependencies.push(id);
                let result = Ty::Unknown(Unknown {
                    variable: slot,
                    causes: vec![id],
                });
                self.record_expression(origin.expression, result.clone());
                return result;
            }
        };
        if parameters.len() == arguments.len() {
            for (expected, argument) in parameters.iter().zip(arguments) {
                self.equal_with_evidence(
                    expected,
                    &argument.ty,
                    argument.origin.clone(),
                    evidence.clone(),
                );
            }
        } else {
            self.equal_with_evidence(
                &Ty::function(parameters, result.clone()),
                &Ty::function(
                    arguments.iter().map(|a| a.ty.clone()).collect(),
                    result.clone(),
                ),
                origin.clone(),
                evidence,
            );
        }
        self.record_expression(origin.expression, result.clone());
        result
    }

    fn resolve<'a>(&'a self, ty: &'a Ty, evidence: &mut Vec<OriginId>) -> &'a Ty {
        match ty {
            Ty::Var(id) => {
                evidence.extend(&self.variables[*id].evidence);
                self.variables[*id]
                    .binding
                    .as_ref()
                    .map_or(ty, |t| self.resolve(t, evidence))
            }
            _ => ty,
        }
    }

    /// Apply one atomic structural equality. Concrete failure rolls back its
    /// inference; blocked checks retain independent information and error causes.
    /// Types are borrowed; the source requirement is retained by the session.
    ///
    /// # Panics
    /// Panics if an input type belongs to another body.
    pub fn equal(&mut self, expected: &Ty, actual: &Ty, origin: Origin) -> Outcome {
        self.equal_with_evidence(expected, actual, origin, Vec::new())
    }

    fn equal_with_evidence(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        origin: Origin,
        evidence: Vec<OriginId>,
    ) -> Outcome {
        self.validate(expected);
        self.validate(actual);
        let current = self.origins.push(origin.clone());
        let snapshot = self.variables.clone();
        match self.unify(expected, actual, current, evidence, Vec::new()) {
            Ok(outcome) => outcome,
            Err(mut conflict) => {
                // Capture the conflicting leaf before rolling back tentative bindings.
                let id = self.diagnostics.next_id();
                let payload = match conflict.reason {
                    ConflictReason::Mismatch => DiagnosticPayload::Mismatch {
                        expected: self.output(&conflict.expected, Some(id)),
                        actual: self.output(&conflict.actual, Some(id)),
                    },
                    ConflictReason::InfiniteType => DiagnosticPayload::InfiniteType {
                        expected: self.output(&conflict.expected, Some(id)),
                        actual: self.output(&conflict.actual, Some(id)),
                    },
                    ConflictReason::Arity { expected, actual } => {
                        DiagnosticPayload::Arity { expected, actual }
                    }
                };
                self.variables = snapshot;
                conflict.evidence.retain(|i| *i != current);
                conflict.evidence.sort_unstable();
                conflict.evidence.dedup();
                self.diagnostics.push(TypeDiagnostic {
                    id,
                    payload,
                    origin,
                    evidence: conflict
                        .evidence
                        .iter()
                        .map(|i| self.origins[*i].clone())
                        .collect(),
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
        mut evidence: Vec<OriginId>,
        path: Vec<TypePath>,
    ) -> Result<Outcome, Box<Conflict>> {
        let expected = self.resolve(expected, &mut evidence).clone();
        let actual = self.resolve(actual, &mut evidence).clone();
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
                        evidence,
                        path,
                    }));
                }
                evidence.push(current);
                if let Ty::Var(target) = ty {
                    self.variables[*target].owner =
                        self.variables[*target].owner.min(self.variables[*id].owner);
                    // Evidence belongs to the equivalence class, not only the
                    // directed parent edge chosen to represent the equality.
                    self.variables[*target].evidence.extend(&evidence);
                    self.variables[*target].evidence.sort_unstable();
                    self.variables[*target].evidence.dedup();
                }
                let dependencies = self.variables[*id].dependencies.clone();
                let blocked = Self::contains_unknown(ty);
                let learned = self.learn_structure(ty, current);
                self.depend_on(&learned, &dependencies);
                self.variables[*id].binding = Some(learned);
                self.variables[*id].evidence = evidence;
                Ok(if blocked {
                    Outcome::Blocked
                } else {
                    Outcome::Satisfied
                })
            }
            (Ty::Vec(a), Ty::Vec(b)) => {
                let mut path = path;
                path.push(TypePath::Element);
                self.unify(a, b, current, evidence, path)
            }
            (Ty::Fn(a, ar), Ty::Fn(b, br)) if a.len() == b.len() => {
                let mut outcome = Outcome::Satisfied;
                for (index, (a, b)) in a.iter().zip(b).enumerate() {
                    let mut child = path.clone();
                    child.push(TypePath::Parameter(index));
                    if self.unify(a, b, current, evidence.clone(), child)? == Outcome::Blocked {
                        outcome = Outcome::Blocked;
                    }
                }
                let mut child = path;
                child.push(TypePath::Return);
                if self.unify(ar, br, current, evidence, child)? == Outcome::Blocked {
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
                evidence,
                path,
            })),
            _ => Err(Box::new(Conflict {
                reason: ConflictReason::Mismatch,
                expected,
                actual,
                evidence,
                path,
            })),
        }
    }

    fn contains_unknown(ty: &Ty) -> bool {
        match ty {
            Ty::Unknown(_) => true,
            Ty::Vec(element) => Self::contains_unknown(element),
            Ty::Fn(parameters, result) => {
                parameters.iter().any(Self::contains_unknown) || Self::contains_unknown(result)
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
            Ty::Vec(element) => Ty::vector(self.learn_structure(element, current)),
            Ty::Fn(parameters, result) => Ty::function(
                parameters
                    .iter()
                    .map(|p| self.learn_structure(p, current))
                    .collect(),
                self.learn_structure(result, current),
            ),
            _ => ty.clone(),
        }
    }

    fn depend_on(&mut self, ty: &Ty, causes: &[DiagnosticId]) {
        match self.resolve(ty, &mut Vec::new()).clone() {
            Ty::Var(id) => {
                let dependencies = &mut self.variables[id].dependencies;
                dependencies.extend(causes);
                dependencies.sort_unstable();
                dependencies.dedup();
            }
            Ty::Vec(element) => self.depend_on(&element, causes),
            Ty::Fn(parameters, result) => {
                for parameter in &parameters {
                    self.depend_on(parameter, causes);
                }
                self.depend_on(&result, causes);
            }
            _ => {}
        }
    }

    fn occurs(&self, variable: TyVarId, ty: &Ty) -> bool {
        match self.resolve(ty, &mut Vec::new()) {
            Ty::Var(id) => *id == variable,
            Ty::Vec(element) => self.occurs(variable, element),
            Ty::Fn(parameters, result) => {
                parameters.iter().any(|t| self.occurs(variable, t)) || self.occurs(variable, result)
            }
            _ => false,
        }
    }

    fn output(&self, ty: &Ty, fallback: Option<DiagnosticId>) -> Type {
        match self.resolve(ty, &mut Vec::new()) {
            Ty::Int => Type::Int,
            Ty::Bool => Type::Bool,
            Ty::Unit => Type::Unit,
            Ty::Param(id) => Type::Param(*id),
            Ty::Unknown(unknown) => Type::Unknown(unknown.clone()),
            Ty::Vec(element) => Type::Vec(Box::new(self.output(element, fallback))),
            Ty::Fn(parameters, result) => Type::Fn(
                parameters
                    .iter()
                    .map(|t| self.output(t, fallback))
                    .collect(),
                Box::new(self.output(result, fallback)),
            ),
            Ty::Var(id) => {
                Type::Unknown(self.unknowns.get(id).cloned().unwrap_or_else(|| Unknown {
                    variable: *id,
                    causes: vec![fallback.expect("unresolved type must have a diagnostic")],
                }))
            }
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
                },
                origin: self.origins[group.origin].clone(),
                evidence: Vec::new(),
                path: Vec::new(),
            });
            for slot in group.variables {
                self.unknowns.insert(
                    slot,
                    Unknown {
                        variable: slot,
                        causes: vec![id],
                    },
                );
            }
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
            Ty::Vec(element) => self.validate(element),
            Ty::Fn(parameters, result) => {
                for parameter in parameters {
                    self.validate(parameter);
                }
                self.validate(result);
            }
            _ => {}
        }
    }
}
