//! Portable declarations contain no body-owned inference variables.
use crate::{DiagnosticId, Origin, Ty, TypeResolver};
use compose_resolve::SymbolId;
use std::collections::BTreeMap;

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
        substitutions: &BTreeMap<SymbolId, Ty>,
    ) -> Ty;
}

impl LowerDeclared for DeclaredType {
    fn lower(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        substitutions: &BTreeMap<SymbolId, Ty>,
    ) -> Ty {
        match self {
            Self::Int => Ty::Int,
            Self::Bool => Ty::Bool,
            Self::Unit => Ty::Unit,
            Self::Never => Ty::Never,
            Self::App(name, args) => Ty::App(
                name.clone(),
                args.iter()
                    .map(|t| t.lower(solver, origin, substitutions))
                    .collect(),
            ),
            Self::Str => Ty::Str,
            Self::Var(v) => match *v {},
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
}

impl InstantiateDeclaration for DeclaredSignature {
    fn instantiate(&self, solver: &mut TypeResolver, origin: &Origin) -> Ty {
        let substitutions: BTreeMap<_, _> = self
            .type_parameters
            .iter()
            .map(|id| (*id, solver.fresh_parameter(*id, origin.clone())))
            .collect();
        for (ty, interface) in &self.bounds {
            let ty = ty.lower(solver, origin, &substitutions);
            solver.require_bound(ty, interface.clone(), origin.clone());
        }
        DeclaredType::Fn(self.parameters.clone(), Box::new(self.result.clone())).lower(
            solver,
            origin,
            &substitutions,
        )
    }
}
