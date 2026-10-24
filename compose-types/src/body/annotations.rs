//! Local annotations resolve names and preserve written type requirements.
//!
//! Local placeholders allocate holes in the supplied body session; complete
//! annotations also retain portable types for declaration evidence.

use super::{AstType, BTreeMap, Body, Origin, OriginKind, Ty, TypeForm};
use crate::declared::LowerDeclared;
use compose_syntax::ast::AstNode;

impl Body<'_, '_> {
    pub(super) fn annotation_contains_infer(annotation: AstType<'_>) -> bool {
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

    pub(super) fn lower_local_annotation(&mut self, annotation: AstType<'_>, owner: &Origin) -> Ty {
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

    pub(super) fn local_annotation(
        &mut self,
        annotation: AstType<'_>,
        owner: &Origin,
    ) -> (Ty, Option<crate::DeclaredType>) {
        if Self::annotation_contains_infer(annotation) {
            (self.lower_local_annotation(annotation, owner), None)
        } else {
            let declared =
                self.file
                    .annotation_with_self(annotation, &self.generics, self.self_type.as_ref());
            self.file.warn_existential(&declared, annotation.span());
            let lowered = declared.lower(&mut self.solver, owner, &BTreeMap::new());
            (lowered, Some(declared))
        }
    }
}
