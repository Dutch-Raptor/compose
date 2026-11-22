//! Portable declarations contain no body-owned inference variables.
use crate::{DiagnosticId, Origin, Ty, TypeResolver};
use compose_typeinfo::TypeParameterId;
use std::collections::BTreeMap;

pub(crate) fn unreachable_leaf<T, Leaf>(_: &Leaf) -> T {
    unreachable!("portable types cannot contain inference or error leaves")
}

/// A portable source type; invalid annotations retain their original diagnostic.
pub type DeclaredType = compose_typeinfo::TypeExpr<std::convert::Infallible, DiagnosticId>;

/// A source signature whose generic binders are independent of body solvers.
pub type DeclaredSignature = compose_typeinfo::FunctionSignature<DeclaredType>;

/// Import a declaration into one body without sharing inference state.
pub(crate) trait LowerDeclared {
    /// Substitute bound parameters and import recovery causes into this solver.
    fn lower(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        substitutions: &BTreeMap<TypeParameterId, Ty>,
    ) -> Ty;
}

impl LowerDeclared for DeclaredType {
    fn lower(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        substitutions: &BTreeMap<TypeParameterId, Ty>,
    ) -> Ty {
        match self {
            Self::Projection(projection) => {
                let projection =
                    projection.map(|component| component.lower(solver, origin, substitutions));
                solver.project(projection, origin)
            }
            Self::Int => Ty::Int,
            Self::Bool => Ty::Bool,
            Self::Unit => Ty::Unit,
            Self::Never => Ty::Never,
            Self::App(name, args) => {
                let arguments = args
                    .iter()
                    .map(|t| t.lower(solver, origin, substitutions))
                    .collect::<Vec<_>>();
                solver.require_well_formed(name, &arguments, origin);
                Ty::App(name.clone(), arguments)
            }
            Self::Str => Ty::Str,
            Self::Var(variable) => unreachable_leaf(variable),
            Self::Fn(parameters, result) => Ty::function_with_parameters(
                parameters
                    .iter()
                    .map(|parameter| {
                        parameter.map_type(parameter.ty.lower(solver, origin, substitutions))
                    })
                    .collect(),
                result.lower(solver, origin, substitutions),
            ),
            Self::Param(id) => substitutions.get(id).cloned().unwrap_or(Ty::Param(*id)),
            Self::Unknown(cause) => solver.import_error(*cause, origin.clone()),
        }
    }
}
/// Freshen a callable declaration for a single use.
pub(crate) trait InstantiateDeclaration {
    /// Give each generic binder one fresh variable shared across this signature.
    fn instantiate(&self, solver: &mut TypeResolver, origin: &Origin) -> Ty;
    fn instantiate_with(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        substitutions: BTreeMap<TypeParameterId, Ty>,
    ) -> Ty;
}

impl InstantiateDeclaration for DeclaredSignature {
    fn instantiate(&self, solver: &mut TypeResolver, origin: &Origin) -> Ty {
        self.instantiate_with(solver, origin, BTreeMap::new())
    }

    fn instantiate_with(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        mut substitutions: BTreeMap<TypeParameterId, Ty>,
    ) -> Ty {
        for id in &self.type_parameters {
            substitutions
                .entry(*id)
                .or_insert_with(|| solver.fresh_parameter(*id, origin.clone()));
        }
        solver.record_instantiation(origin.expression, substitutions.clone());
        for (ty, interface, mode) in &self.bounds {
            let ty = ty.lower(solver, origin, &substitutions);
            let interface = interface.lower(solver, origin, &substitutions);
            solver.require_bound(ty, interface, *mode, origin.clone());
        }
        // A binding constrains the selected implementation's assignment; it never selects
        // the implementation, so the projection is equated after it is lowered.
        for binding in &self.bindings {
            let projected = DeclaredType::Projection(Box::new(binding.projection.clone())).lower(
                solver,
                origin,
                &substitutions,
            );
            let expected = binding.ty.lower(solver, origin, &substitutions);
            solver.equal(&expected, &projected, origin.clone());
        }
        DeclaredType::Fn(self.parameters.clone(), Box::new(self.result.clone())).lower(
            solver,
            origin,
            &substitutions,
        )
    }
}
