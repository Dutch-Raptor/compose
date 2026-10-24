//! Local annotations resolve names and preserve written type requirements.
//!
//! Local placeholders allocate holes in the supplied body session; complete
//! annotations also retain portable types for declaration evidence.

use super::Body;
use crate::declared::LowerDeclared;
use crate::{Origin, OriginKind, Ty};
use compose_syntax::ast::AstNode;
use compose_syntax::ast::ty::{Type as AstType, TypeForm};
use std::collections::BTreeMap;

/// `LocalAnnotation` retains a body type and its complete written declaration, when available.
///
/// A placeholder-containing annotation has no portable declaration. Its holes
/// belong to the supplied definition origin and remain open to later constraints.
pub(super) struct LocalAnnotation {
    ty: Ty,
    declaration: Option<crate::DeclaredType>,
}

impl LocalAnnotation {
    /// `into_parts` returns the working type and any corresponding portable declaration.
    ///
    /// The portable declaration records syntax without inference placeholders;
    /// it may still contain diagnostic recovery information.
    pub(super) fn into_parts(self) -> (Ty, Option<crate::DeclaredType>) {
        (self.ty, self.declaration)
    }
}

impl Body<'_, '_> {
    /// `annotation_contains_infer` reports whether any nested annotation uses a placeholder.
    fn annotation_contains_infer(annotation: AstType<'_>) -> bool {
        match annotation.form() {
            TypeForm::Infer => true,
            TypeForm::Function { parameters, result } => {
                parameters
                    .function_parameters()
                    .any(|parameter| Self::annotation_contains_infer(parameter.ty()))
                    || result.is_some_and(Self::annotation_contains_infer)
            }
            TypeForm::Named { arguments, .. } => arguments
                .is_some_and(|arguments| arguments.items().any(Self::annotation_contains_infer)),
            TypeForm::Unit | TypeForm::Never | TypeForm::Missing => false,
        }
    }

    /// `lower_local_annotation` lowers partial syntax into this body's inference session.
    /// Placeholder holes retain the supplied definition owner. Invalid names and
    /// shapes produce recovery types with their originating diagnostics.
    fn lower_local_annotation(&mut self, annotation: AstType<'_>, owner: &Origin) -> Ty {
        match annotation.form() {
            TypeForm::Infer => self.solver.fresh(owner.clone()),
            TypeForm::Unit => Ty::Unit,
            TypeForm::Never => Ty::Never,
            TypeForm::Missing => self.error(annotation.span(), "missing type annotation"),
            TypeForm::Function { parameters, result } => {
                let parameters = parameters
                    .function_parameters()
                    .map(|parameter| {
                        let ty = self.lower_local_annotation(parameter.ty(), owner);
                        if parameter.is_optional() {
                            compose_typeinfo::FunctionParameter::optional(
                                parameter.name().expect("named").as_str().into(),
                                ty,
                            )
                        } else if parameter.is_variadic() {
                            compose_typeinfo::FunctionParameter::variadic(None, ty)
                        } else {
                            compose_typeinfo::FunctionParameter::positional(ty)
                        }
                    })
                    .collect::<Vec<_>>();
                if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
                    self.file.error(annotation.span(), message);
                }
                let result = match result {
                    Some(result) => self.lower_local_annotation(result, owner),
                    None => self.error(annotation.span(), "missing function result type"),
                };
                Ty::function_with_parameters(parameters, result)
            }
            TypeForm::Named { name, arguments } => {
                if name.as_str() == "Self" && arguments.is_none() {
                    return match self.self_type.clone() {
                        Some(ty) => ty.lower(&mut self.solver, owner, &BTreeMap::new()),
                        None => self.error(
                            annotation.span(),
                            "Self is only available in an interface or impl",
                        ),
                    };
                }
                let Some(symbol) = self.file.symbol(name.span()) else {
                    return self.error(annotation.span(), "unresolved type");
                };
                let arguments: Vec<_> = arguments
                    .into_iter()
                    .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                    .map(|argument| self.lower_local_annotation(argument, owner))
                    .collect();
                if arguments.is_empty()
                    && let Some(parameter) = self
                        .file
                        .source
                        .resolution
                        .symbol_table()
                        .type_parameter_id(symbol)
                        .filter(|id| self.generics.contains(id))
                {
                    return Ty::Param(parameter);
                }
                let Some(template) = self.file.declarations.types().get(&symbol).cloned() else {
                    return self.error(annotation.span(), "unsupported type or type arguments");
                };
                match template {
                    crate::DeclaredType::App(identity, parameters)
                        if parameters.len() == arguments.len() =>
                    {
                        self.solver
                            .require_well_formed(&identity, &arguments, owner);
                        Ty::App(identity, arguments)
                    }
                    template if arguments.is_empty() => template.lower(
                        &mut self.solver,
                        &self.file.origin(annotation.span(), OriginKind::Annotation),
                        &BTreeMap::new(),
                    ),
                    _ => self.error(annotation.span(), "unsupported type or type arguments"),
                }
            }
        }
    }

    /// `local_annotation` lowers a local type while retaining complete written syntax.
    /// Annotations containing placeholders return body-owned holes without a
    /// portable declaration. Complete syntax retains a declaration for evidence.
    pub(super) fn local_annotation(
        &mut self,
        annotation: AstType<'_>,
        owner: &Origin,
    ) -> LocalAnnotation {
        if Self::annotation_contains_infer(annotation) {
            LocalAnnotation {
                ty: self.lower_local_annotation(annotation, owner),
                declaration: None,
            }
        } else {
            let declared =
                self.file
                    .annotation_with_self(annotation, &self.generics, self.self_type.as_ref());
            self.file.warn_existential(&declared, annotation.span());
            let lowered = declared.lower(&mut self.solver, owner, &BTreeMap::new());
            LocalAnnotation {
                ty: lowered,
                declaration: Some(declared),
            }
        }
    }
}
