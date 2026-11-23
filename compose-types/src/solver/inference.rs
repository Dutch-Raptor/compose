//! Transactional storage for one body's inference graph and source origins.

use super::{
    BTreeSet, Conflict, ConflictReason, DiagnosticId, DiagnosticPayload, FunctionParameterSlot,
    IncompleteDefinition, InferenceEvidence, Outcome, Provenance, Ty, Type, TypeArgumentSlot,
    TypeDiagnostic, TypePath, TypeResolver, UnificationContext, Variable,
};
use crate::storage::{IdStore, OriginId};
use crate::{Origin, TyVarId, Unknown};
use compose_typeinfo::TypeParameterId;
use std::collections::BTreeMap;

/// Mutable inference graph together with the output state derived from it.
pub(super) struct InferenceState {
    /// Body-owned variables and their accepted bindings.
    variables: IdStore<TyVarId, Variable>,
    /// Append-only source requirements; insertion order defines precedence.
    origins: IdStore<OriginId, Origin>,
    /// Finalized unavailable leaves, keyed by unresolved representative identity.
    unknowns: BTreeMap<TyVarId, Unknown>,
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

impl TypeResolver {
    /// Resolves inference-variable heads throughout a type without finalizing holes.
    pub(super) fn normalized(&self, ty: &Ty) -> Ty {
        match self.head(ty) {
            Ty::App(name, args) => Ty::App(name, args.iter().map(|t| self.normalized(t)).collect()),
            Ty::Fn(parameters, result) => Ty::Fn(
                parameters
                    .iter()
                    .map(|p| p.map_type(self.normalized(&p.ty)))
                    .collect(),
                Box::new(self.normalized(&result)),
            ),
            Ty::Projection(projection) => Ty::Projection(Box::new(
                projection.map(|component| self.normalized(component)),
            )),
            other => other,
        }
    }

    /// Allocate an inference hole whose annotation site is this definition.
    pub fn fresh(&mut self, origin: Origin) -> Ty {
        let owner = self.inference.origins.push(origin);
        let id = self.inference.variables.push(Variable {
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
            self.inference.variables[created].owner = self.inference.variables[*owner].owner;
        }
        Ty::Var(created)
    }

    /// Allocates a fresh use-site variable associated with one declared binder.
    pub(crate) fn fresh_parameter(&mut self, parameter: TypeParameterId, origin: Origin) -> Ty {
        let ty = self.fresh(origin);
        let Ty::Var(id) = ty else { unreachable!() };
        self.inference.variables[id].parameter =
            Some((self.inference.variables[id].owner, parameter));
        ty
    }

    /// Represent unavailable information caused by an already recorded external
    /// error. The caller retains that diagnostic; this session only references it.
    pub fn import_error(&mut self, cause: DiagnosticId, origin: Origin) -> Ty {
        self.external_errors.insert(cause);
        let Ty::Var(variable) = self.fresh(origin) else {
            unreachable!()
        };
        self.inference.variables[variable].dependencies.push(cause);
        Ty::Unknown(Unknown {
            parameter: None,
            variable,
            causes: vec![cause],
        })
    }

    /// Excuse every unresolved part of `ty` from inference diagnostics, because the
    /// already recorded external error `cause` is why the source could not settle it.
    pub fn excuse(&mut self, ty: &Ty, cause: DiagnosticId) {
        self.external_errors.insert(cause);
        self.depend_on(ty, &[cause]);
    }

    /// Return the source that introduced an inference variable without resolving
    /// through it. Deferred operations use this to keep diagnostics attached to
    /// the expression that supplied a value, rather than to the operation that
    /// happened to wake up later.
    pub(crate) fn owner_origin(&self, ty: &Ty) -> Option<Origin> {
        let Ty::Var(variable) = ty else {
            return None;
        };
        Some(self.inference.origins[self.inference.variables[*variable].owner].clone())
    }

    /// Resolve leading variables for member discovery without adding constraints.
    pub(crate) fn head(&self, ty: &Ty) -> Ty {
        self.resolve(ty, &mut Provenance::default()).clone()
    }

    /// Follows leading variable bindings while accumulating their provenance.
    pub(super) fn resolve<'a>(&'a self, ty: &'a Ty, provenance: &mut Provenance) -> &'a Ty {
        match ty {
            Ty::Var(id) => {
                provenance.inherit(&self.inference.variables[*id].provenance);
                self.inference.variables[*id]
                    .binding
                    .as_ref()
                    .map_or(ty, |t| self.resolve(t, provenance))
            }
            _ => ty,
        }
    }

    /// Preserve facts when a projection (such as a function result) leaves its
    /// containing type. This adds no establishment or inference requirement.
    pub(super) fn carry_provenance(
        &mut self,
        ty: Ty,
        provenance: Provenance,
        origin: &Origin,
    ) -> Ty {
        if provenance.establishment.is_none() && provenance.components.is_empty() {
            return ty;
        }
        let owner = self.inference.origins.push(origin.clone());
        Ty::Var(self.inference.variables.push(Variable {
            parameter: None,
            binding: Some(ty),
            provenance,
            owner,
            dependencies: Vec::new(),
        }))
    }

    /// Attach the source of a known type without introducing an equality.
    /// Structural projections and aliases carry this evidence just like inferred facts.
    pub(crate) fn declared(&mut self, ty: Ty, origin: &Origin) -> Ty {
        self.validate(&ty);
        let current = self.inference.origins.push(origin.clone());
        let provenance = self.establish(&ty, Provenance::default(), current);
        self.carry_provenance(ty, provenance, origin)
    }

    /// Runs an equality transaction with provenance inherited from a projection.
    pub(super) fn equal_with_provenance(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        origin: Origin,
        provenance: Provenance,
    ) -> Outcome {
        self.validate(expected);
        self.validate(actual);
        let current = self.inference.origins.push(origin.clone());
        let checkpoint = self.inference.checkpoint();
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
                        origin: self.inference.origins[origin].clone(),
                        inferred: self.output(&ty, Some(id)),
                    })
                });
                self.inference.rollback(checkpoint);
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
    pub(super) fn unify(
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
                        current,
                        expected_provenance: &expected_provenance,
                        actual_provenance: &actual_provenance,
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
    pub(super) fn unify_applications(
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
    pub(super) fn function_parameters_match(
        expected: &[compose_typeinfo::FunctionParameter<Ty>],
        actual: &[compose_typeinfo::FunctionParameter<Ty>],
    ) -> bool {
        compose_typeinfo::semantic::align_parameters(expected, actual).is_some()
    }

    /// Unifies a shape-compatible function pair and its result component.
    pub(super) fn unify_functions(
        &mut self,
        expected_parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        expected_result: &Ty,
        actual_parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        actual_result: &Ty,
        context: UnificationContext<'_>,
    ) -> Result<Outcome, Box<Conflict>> {
        let mut outcome = Outcome::Satisfied;
        let pairs =
            compose_typeinfo::semantic::align_parameters(expected_parameters, actual_parameters)
                .expect("validated callable shape");
        for pair in pairs {
            let expected_parameter = pair.expected;
            let actual_parameter = pair.actual;
            let step = TypePath::Parameter(pair.slot);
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
    pub(super) fn bind_variable(
        &mut self,
        id: TyVarId,
        ty: &Ty,
        inherited: Provenance,
        current: OriginId,
    ) -> Outcome {
        if let Ty::Var(target) = ty {
            self.inference.merge_identity(id, *target);
        }
        let provenance = self.establish(ty, inherited, current);
        let dependencies = self.inference.variables[id].dependencies.clone();
        let blocked = Self::contains_unknown(ty);
        let learned = self.learn_structure(ty, current);
        self.depend_on(&learned, &dependencies);
        self.inference.variables[id].binding = Some(learned);
        self.inference.record_binding(id);
        self.inference.variables[id].provenance = provenance;
        if blocked {
            Outcome::Blocked
        } else {
            Outcome::Satisfied
        }
    }

    /// Record only newly known components. Existing facts keep their original
    /// establishment; unresolved variables retain identity without an explanation.
    pub(super) fn establish(
        &self,
        ty: &Ty,
        mut provenance: Provenance,
        current: OriginId,
    ) -> Provenance {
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
    pub(super) fn contains_unknown(ty: &Ty) -> bool {
        match ty {
            Ty::Unknown(_) => true,
            Ty::App(_, args) => args.iter().any(Self::contains_unknown),
            Ty::Projection(projection) => projection.components().any(Self::contains_unknown),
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
    pub(super) fn learn_structure(&mut self, ty: &Ty, current: OriginId) -> Ty {
        match ty {
            Ty::Unknown(unknown) => {
                let slot = self.fresh(self.inference.origins[current].clone());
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
            Ty::Projection(projection) => Ty::Projection(Box::new(
                projection.map(|component| self.learn_structure(component, current)),
            )),
            _ => ty.clone(),
        }
    }

    /// Propagates error causes to every unresolved leaf of a type.
    pub(super) fn depend_on(&mut self, ty: &Ty, causes: &[DiagnosticId]) {
        match self.resolve(ty, &mut Provenance::default()).clone() {
            Ty::Var(id) => {
                let dependencies = &mut self.inference.variables[id].dependencies;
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
            Ty::Projection(projection) => {
                for component in projection.components() {
                    self.depend_on(component, causes);
                }
            }
            _ => {}
        }
    }

    /// Detects whether binding `variable` to `ty` would create a recursive type.
    pub(super) fn occurs(&self, variable: TyVarId, ty: &Ty) -> bool {
        match self.resolve(ty, &mut Provenance::default()) {
            Ty::Var(id) => *id == variable,
            Ty::App(_, args) => args.iter().any(|t| self.occurs(variable, t)),
            Ty::Projection(projection) => projection
                .components()
                .any(|component| self.occurs(variable, component)),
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
    pub(super) fn output(&self, ty: &Ty, fallback: Option<DiagnosticId>) -> Type {
        match self.resolve(ty, &mut Provenance::default()) {
            Ty::Projection(projection) => Type::Projection(Box::new(
                projection.map(|component| self.output(component, fallback)),
            )),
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
            Ty::Var(id) => {
                Type::Unknown(self.inference.unknowns.get(id).cloned().unwrap_or_else(|| {
                    Unknown {
                        parameter: self.inference.variables[*id]
                            .parameter
                            .map(|(_, parameter)| parameter),
                        variable: *id,
                        causes: vec![fallback.expect("unresolved type must have a diagnostic")],
                    }
                }))
            }
        }
    }

    /// Groups unresolved variables by annotation owner and assigns diagnostic causes.
    pub(super) fn finalize_unknowns(&mut self) {
        let mut groups: Vec<IncompleteDefinition> = Vec::new();
        for (id, variable) in self.inference.variables.iter() {
            if variable.binding.is_some() {
                continue;
            }
            if !variable.dependencies.is_empty() {
                self.inference.unknowns.insert(
                    id,
                    Unknown {
                        variable: id,
                        parameter: variable.parameter.map(|(_, parameter)| parameter),
                        causes: variable.dependencies.clone(),
                    },
                );
                continue;
            }
            if let Some(group) = groups.iter_mut().find(|group| {
                self.inference.origins[group.origin] == self.inference.origins[variable.owner]
            }) {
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
                origin: self.inference.origins[group.origin].clone(),
                inference: None,
                path: Vec::new(),
            });
            for slot in group.variables {
                self.inference.unknowns.insert(
                    slot,
                    Unknown {
                        variable: slot,
                        parameter: self.inference.variables[slot]
                            .parameter
                            .map(|(_, parameter)| parameter),
                        causes: vec![id],
                    },
                );
            }
        }
    }

    /// Freezes the enclosing inferred type for each missing-type diagnostic.
    pub(super) fn attach_inference_contexts(&mut self) {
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
    pub(super) fn attach_annotation_suggestions(&mut self) {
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

    /// Verifies recursively that all solver-owned leaves belong to this session.
    pub(super) fn validate(&self, ty: &Ty) {
        match ty {
            Ty::Var(id) => self.inference.variables.validate(*id),
            Ty::Unknown(unknown) => self.inference.variables.validate(unknown.variable),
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
            Ty::Projection(projection) => {
                for component in projection.components() {
                    self.validate(component);
                }
            }
            _ => {}
        }
    }

    /// Records a non-callable diagnostic and returns its dependent recovery type.
    pub(super) fn not_callable(
        &mut self,
        actual: &Ty,
        origin: &Origin,
        provenance: &Provenance,
    ) -> Ty {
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
                    origin: self.inference.origins[establishment].clone(),
                    inferred: actual.clone(),
                })
            }),
            path: Vec::new(),
        });
        let Ty::Var(variable) = self.fresh(origin.clone()) else {
            unreachable!()
        };
        self.inference.variables[variable].dependencies.push(id);
        Ty::Unknown(Unknown {
            parameter: None,
            variable,
            causes: vec![id],
        })
    }
}
