//! Associated type projections: normalization through selected implementations, and
//! deferral while a projection's target is still being inferred.
//!
//! Lowering a projection either produces its normalized type or a fresh variable that
//! stands for it. Deferred projections are retried by [`TypeResolver::settle_projections`];
//! a projected result never drives the search for the implementation that supplies it.

use super::{BTreeMap, DiagnosticPayload, Origin, Ty, TypeDiagnostic, TypeResolver};
use crate::DiagnosticId;
use compose_typeinfo::semantic::Projection;
use compose_typeinfo::{AssociatedTypeId, ImplementationId, TypeParameterId};

/// Nested assignment expansions allowed before lowering gives up on one projection.
///
/// Source assignments are checked for cycles before bodies are checked, so reaching
/// this depth indicates a declaration that escaped that validation.
const MAX_EXPANSION_DEPTH: usize = 64;

/// A projection whose implementation could not be selected when it was lowered.
struct PendingProjection {
    /// Projection with solver-owned components that later constraints may resolve.
    projection: Projection<Ty>,
    /// Variable that surrounding expressions use in place of the projected type.
    output: Ty,
    /// Operation that introduced the projection, used for its diagnostics.
    origin: Origin,
}

/// Projection obligations and declared equalities owned by one body session.
#[derive(Default)]
pub(super) struct ProjectionState {
    /// Projections waiting for their target or interface arguments to be inferred.
    pending: Vec<PendingProjection>,
    /// Equalities declared by bounds such as `T: Container<Item = Int>`.
    bindings: Vec<(Projection<Ty>, Ty)>,
    /// Assignment expansions currently being lowered.
    depth: usize,
}

/// How far a projection normalizes with the current inference state.
enum Normalization {
    /// A declared equality supplies the projected type.
    Bound(Ty),
    /// One implementation applies; its assignment is instantiated with `substitutions`.
    Selected {
        implementation: ImplementationId,
        substitutions: BTreeMap<TypeParameterId, Ty>,
    },
    /// The target is rigid, so the projection remains symbolic.
    Symbolic(Projection<Ty>),
    /// More inference is needed before an implementation can be selected.
    Blocked,
    /// Recovery from earlier errors prevents selection.
    Unavailable(Vec<DiagnosticId>),
    /// No implementation provides the interface for this fully known target.
    Missing(Projection<Ty>),
}

impl TypeResolver {
    /// Returns the type denoted by `projection`, or a variable that stands for it until
    /// inference determines enough of the target to select an implementation.
    pub(crate) fn project(&mut self, projection: Projection<Ty>, origin: &Origin) -> Ty {
        match self.normalize_projection(&projection) {
            Normalization::Bound(ty) => ty,
            Normalization::Selected {
                implementation,
                substitutions,
            } => self.instantiate_assignment(
                implementation,
                projection.member,
                &substitutions,
                origin,
            ),
            Normalization::Symbolic(projection) => Ty::Projection(Box::new(projection)),
            Normalization::Unavailable(causes) => {
                let ty = self.fresh(origin.clone());
                self.depend_on(&ty, &causes);
                ty
            }
            Normalization::Missing(projection) => self.missing_projection(&projection, origin),
            Normalization::Blocked => {
                let output = self.fresh(origin.clone());
                self.projections.pending.push(PendingProjection {
                    projection,
                    output: output.clone(),
                    origin: origin.clone(),
                });
                output
            }
        }
    }

    /// Makes a declared equality available while checking a generic body.
    pub(crate) fn assume_binding(&mut self, projection: Projection<Ty>, ty: Ty) {
        self.projections.bindings.push((projection, ty));
    }

    /// Normalizes deferred projections whose targets inference has since determined.
    ///
    /// Each normalized projection is equated with the variable that stood for it, which
    /// may unblock further projections; settlement repeats until no projection advances.
    pub(crate) fn settle_projections(&mut self) {
        loop {
            let pending = std::mem::take(&mut self.projections.pending);
            let mut advanced = false;
            for entry in pending {
                let ty = match self.normalize_projection(&entry.projection) {
                    Normalization::Blocked => {
                        self.projections.pending.push(entry);
                        continue;
                    }
                    Normalization::Bound(ty) => ty,
                    Normalization::Selected {
                        implementation,
                        substitutions,
                    } => self.instantiate_assignment(
                        implementation,
                        entry.projection.member,
                        &substitutions,
                        &entry.origin,
                    ),
                    Normalization::Symbolic(projection) => Ty::Projection(Box::new(projection)),
                    Normalization::Unavailable(causes) => {
                        self.depend_on(&entry.output, &causes);
                        advanced = true;
                        continue;
                    }
                    Normalization::Missing(projection) => {
                        self.missing_projection(&projection, &entry.origin)
                    }
                };
                advanced = true;
                self.equal(&entry.output, &ty, entry.origin);
            }
            if !advanced {
                return;
            }
        }
    }

    /// Classifies a projection by what the current bindings determine about its target.
    ///
    /// Declared equalities take precedence, then bounds that keep a rigid target
    /// symbolic, then a matching implementation. Coherence guarantees that a template
    /// matching a partially inferred target is the only implementation it can select.
    fn normalize_projection(&self, projection: &Projection<Ty>) -> Normalization {
        let projection = projection.map(|component| self.normalized(component));
        if let Some((_, ty)) = self
            .projections
            .bindings
            .iter()
            .find(|(bound, _)| bound.map(|component| self.normalized(component)) == projection)
        {
            return Normalization::Bound(ty.clone());
        }
        let interface = Ty::App(projection.interface.clone(), projection.arguments.clone());
        if self.assumes(&projection.target, &interface) {
            return Normalization::Symbolic(projection);
        }
        for (implementation, template) in self.implementation_candidates() {
            let mut substitutions = BTreeMap::new();
            if self.matches_template(&template.target, &projection.target, &mut substitutions)
                && self.matches_template(&template.interface, &interface, &mut substitutions)
            {
                return Normalization::Selected {
                    implementation,
                    substitutions,
                };
            }
        }
        let mut causes = Vec::new();
        let mut variables = false;
        let mut parameters = false;
        for component in projection.components() {
            Self::inspect_components(component, &mut causes, &mut variables, &mut parameters);
        }
        if !causes.is_empty() {
            causes.sort_unstable();
            causes.dedup();
            Normalization::Unavailable(causes)
        } else if variables {
            Normalization::Blocked
        } else if parameters {
            Normalization::Symbolic(projection)
        } else {
            Normalization::Missing(projection)
        }
    }

    /// Records which unresolved leaves a normalized type still contains.
    fn inspect_components(
        ty: &Ty,
        causes: &mut Vec<DiagnosticId>,
        variables: &mut bool,
        parameters: &mut bool,
    ) {
        match ty {
            Ty::Unknown(unknown) => causes.extend(&unknown.causes),
            Ty::Var(_) => *variables = true,
            Ty::Param(_) => *parameters = true,
            Ty::App(_, arguments) => {
                for argument in arguments {
                    Self::inspect_components(argument, causes, variables, parameters);
                }
            }
            Ty::Fn(arguments, result) => {
                for argument in arguments {
                    Self::inspect_components(&argument.ty, causes, variables, parameters);
                }
                Self::inspect_components(result, causes, variables, parameters);
            }
            Ty::Projection(projection) => {
                for component in projection.components() {
                    Self::inspect_components(component, causes, variables, parameters);
                }
            }
            Ty::Int | Ty::Bool | Ty::Str | Ty::Unit | Ty::Never => {}
        }
    }

    /// Lowers an implementation's assignment for the binders matched at this use.
    fn instantiate_assignment(
        &mut self,
        implementation: ImplementationId,
        member: AssociatedTypeId,
        substitutions: &BTreeMap<TypeParameterId, Ty>,
        origin: &Origin,
    ) -> Ty {
        use crate::declared::LowerDeclared;
        let assignment = self
            .interfaces
            .assignments
            .get(&(implementation, member))
            .cloned();
        // A missing assignment was reported with its implementation.
        let Some(assignment) = assignment else {
            return self.fresh(origin.clone());
        };
        if self.projections.depth >= MAX_EXPANSION_DEPTH {
            return self.fresh(origin.clone());
        }
        self.projections.depth += 1;
        let ty = assignment.lower(self, origin, substitutions);
        self.projections.depth -= 1;
        ty
    }

    /// Reports that no implementation supplies a projection and returns recovery for it.
    fn missing_projection(&mut self, projection: &Projection<Ty>, origin: &Origin) -> Ty {
        let id = self.diagnostics.next_id();
        let interface = Ty::App(projection.interface.clone(), projection.arguments.clone());
        self.diagnostics.push(TypeDiagnostic {
            id,
            payload: DiagnosticPayload::MissingImplementation {
                actual: self.output(&projection.target, Some(id)),
                interface: self.output(&interface, Some(id)),
                concrete: false,
                failure: compose_typeinfo::EvidenceFailure::Missing,
            },
            origin: origin.clone(),
            inference: None,
            path: vec![],
        });
        let ty = self.fresh(origin.clone());
        self.depend_on(&ty, &[id]);
        ty
    }
}
