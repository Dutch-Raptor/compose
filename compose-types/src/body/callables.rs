//! Callable checking establishes parameters, captures, and result requirements.
//!
//! Declared functions use isolated body solvers. Lambdas share enclosing
//! inference while replacing return and loop context for their bodies.

use super::{Body, result_expression};
use crate::declared::LowerDeclared;
use crate::{Completion, Origin, OriginKind, Ty, TypeRequirement};
use compose_syntax::ast::{AstNode, FnItem, Lambda, ParamKind};
use compose_typeinfo::FunctionId;
use std::collections::BTreeMap;

impl Body<'_, '_> {
    /// `lambda` checks captures, parameters, and the body in the enclosing inference session.
    /// A supplied callable expectation constrains parameters before body checking;
    /// later uses may resolve holes and pending member accesses left by the body.
    pub(super) fn lambda(&mut self, lambda: Lambda<'_>, expected: Option<&Ty>) -> Completion {
        let owner = self.file.origin(lambda.span(), OriginKind::Definition);
        self.bind_lambda_captures(lambda);
        let parameters = self.lambda_parameters(lambda, &owner);
        self.check_lambda_defaults(lambda, &parameters);
        self.bind_lambda_parameters(lambda, &parameters);

        let result = self.solver.fresh(owner.clone());
        let function = Ty::function_with_parameters(parameters, result.clone());
        if let Some(expected) = expected {
            self.solver.compatible(
                expected,
                &function,
                self.file.origin(lambda.span(), OriginKind::Annotation),
            );
        }
        self.check_lambda_body(lambda, &result, &owner, expected.is_none());
        Completion::Value(function)
    }

    /// `bind_lambda_captures` registers resolved free bindings as read-only snapshots.
    /// Unavailable source bindings produce a capture diagnostic without inventing a value.
    fn bind_lambda_captures(&mut self, lambda: Lambda<'_>) {
        let captures = self
            .file
            .source
            .resolution
            .lambda_captures()
            .get(&self.file.id(lambda.span()))
            .cloned()
            .unwrap_or_default();
        for capture in captures {
            let Some(symbol) = self.file.symbols().get(capture) else {
                continue;
            };
            let compose_resolve::symbol::SymbolOrigin::Capture { source, .. } =
                symbol.symbol_origin
            else {
                continue;
            };
            if !self.bindings.capture(&mut self.solver, capture, source) {
                self.file.error(
                    lambda.span(),
                    "captured value is unavailable in the enclosing body",
                );
            }
        }
    }

    /// `lambda_parameters` lowers annotated parameters and allocates missing types.
    /// All fresh holes belong to the lambda's definition. Invalid parameter forms
    /// produce recovery types while retaining supported parameter modes.
    fn lambda_parameters(
        &mut self,
        lambda: Lambda<'_>,
        owner: &Origin,
    ) -> Vec<compose_typeinfo::FunctionParameter<Ty>> {
        let mut parameters = Vec::new();
        for param in lambda.params().children() {
            let parameter_ty = if param.name().is_none() {
                self.error(param.span(), "only simple lambda parameters are supported")
            } else if let Some(annotation) = param.type_annotation() {
                let (ty, declared) = self.local_annotation(annotation, owner).into_parts();
                if let Some(declared) = declared {
                    self.solver.declared(
                        ty,
                        &self
                            .file
                            .origin(annotation.span(), OriginKind::Declaration)
                            .with_requirement(TypeRequirement {
                                span: annotation.annotation_span(),
                                ty: declared,
                            }),
                    )
                } else {
                    ty
                }
            } else {
                self.solver.fresh(owner.clone())
            };
            let name = param.name().map(|name| name.as_str().to_owned());
            parameters.push(match param.kind() {
                ParamKind::Defaulted(_) => compose_typeinfo::FunctionParameter::optional(
                    name.expect("named"),
                    parameter_ty,
                ),
                ParamKind::Pos(_) if param.is_variadic() => {
                    compose_typeinfo::FunctionParameter::variadic(name, parameter_ty)
                }
                ParamKind::Pos(_) => compose_typeinfo::FunctionParameter::new(name, parameter_ty),
            });
        }
        if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
            self.file.error(lambda.params().span(), message);
        }
        parameters
    }

    /// `check_lambda_defaults` checks defaults before registering parameter names.
    fn check_lambda_defaults(
        &mut self,
        lambda: Lambda<'_>,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
    ) {
        // Defaults are checked before introducing any parameter bindings.
        for (param, parameter) in lambda.params().children().zip(parameters) {
            if let ParamKind::Defaulted(named) = param.kind() {
                let value = self.expr_expected(named.expr(), Some(&parameter.ty));
                if let Some(actual) = value.type_for_check() {
                    self.solver.compatible(
                        &parameter.ty,
                        actual,
                        self.file
                            .origin(named.expr().span(), OriginKind::Annotation),
                    );
                }
            }
        }
    }

    /// `bind_lambda_parameters` registers parameter values with their authored mutability.
    /// A variadic parameter's local binding is a vector of its element type.
    fn bind_lambda_parameters(
        &mut self,
        lambda: Lambda<'_>,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
    ) {
        for (param, parameter) in lambda.params().children().zip(parameters) {
            if let Some(name) = param.name() {
                let ty = if param.is_variadic() {
                    self.file.declarations.vector().cloned().map_or_else(
                        || self.error(param.span(), "variadic binding requires Vec"),
                        |vector| Ty::App(vector, vec![parameter.ty.clone()]),
                    )
                } else {
                    parameter.ty.clone()
                };
                self.bind(name, Completion::Value(ty), param.is_mut());
            }
        }
    }

    /// `check_lambda_body` checks returns and the tail against the lambda result.
    /// The enclosing return and loop context is restored on normal return.
    /// A body without normal completion establishes `Never` for an unresolved result.
    fn check_lambda_body(
        &mut self,
        lambda: Lambda<'_>,
        result: &Ty,
        owner: &Origin,
        inferred_result: bool,
    ) {
        self.with_callable(result.clone(), inferred_result, |body| {
            let completion = body.block_with_expected(lambda.to_untyped(), Some(result));
            if completion.completes_normally()
                && let Some(actual) = completion.type_for_check()
            {
                body.solver.compatible(
                    result,
                    actual,
                    body.return_origin(result_expression(lambda.to_untyped()), lambda.span()),
                );
            }
            if !completion.completes_normally() && matches!(body.solver.head(result), Ty::Var(_)) {
                body.solver.equal(result, &Ty::Never, owner.clone());
            }
        });
    }

    /// `configure_function` installs rigid binders, `Self`, bounds, and a fixed result.
    /// The signature must be the collected declaration for the resolved function.
    pub(super) fn configure_function(
        &mut self,
        symbol: FunctionId,
        item: FnItem<'_>,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) -> Ty {
        self.generics = signature.type_parameters.iter().copied().collect();
        self.self_type = self.file.declarations.method_owner(symbol).cloned();
        self.assume_function_bounds(symbol, signature, origin);
        let result = signature
            .result
            .lower(&mut self.solver, origin, &BTreeMap::new());
        self.context = super::flow::FlowContext::callable(
            result.clone(),
            false,
            item.return_type().map(|annotation| TypeRequirement {
                span: annotation.annotation_span(),
                ty: signature.result.clone(),
            }),
        );
        result
    }

    /// `assume_function_bounds` supplies declared evidence while checking a definition.
    /// An interface default method receives concrete evidence for its own `Self` bound.
    fn assume_function_bounds(
        &mut self,
        symbol: FunctionId,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) {
        for (target, interface, mode) in &signature.bounds {
            let target = target.lower(&mut self.solver, origin, &BTreeMap::new());
            let interface = interface.lower(&mut self.solver, origin, &BTreeMap::new());
            let own_default = self.file.interface.prototype(symbol).is_some()
                && matches!((&target, &interface), (Ty::Param(id), Ty::App(name, _)) if self.file.interface.self_parameter(name) == Some(id));
            self.solver.assume_bound(
                target,
                interface,
                if own_default {
                    compose_typeinfo::EvidenceMode::Concrete
                } else {
                    *mode
                },
            );
        }
        for binding in &signature.bindings {
            let projection = binding
                .projection
                .map(|component| component.lower(&mut self.solver, origin, &BTreeMap::new()));
            let ty = binding.ty.lower(&mut self.solver, origin, &BTreeMap::new());
            self.solver.assume_binding(projection, ty);
        }
    }

    /// `check_parameter_defaults` checks defaults before introducing function parameters.
    pub(super) fn check_parameter_defaults(
        &mut self,
        item: FnItem<'_>,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) {
        // No callable parameter is in scope while checking a default expression.
        for (parameter, declared) in item.params().children().zip(&signature.parameters) {
            if let ParamKind::Defaulted(named) = parameter.kind() {
                let expected = declared
                    .ty
                    .lower(&mut self.solver, origin, &BTreeMap::new());
                let value = self.expr_expected(named.expr(), Some(&expected));
                if let Some(actual) = value.type_for_check() {
                    self.solver.compatible(
                        &expected,
                        actual,
                        self.file
                            .origin(named.expr().span(), OriginKind::Annotation),
                    );
                }
            }
        }
    }

    /// `bind_function_parameters` registers declared types with annotation evidence.
    /// Parameter mutability controls only rebinding inside this function;
    /// variadic parameters bind vectors rather than individual element values.
    pub(super) fn bind_function_parameters(
        &mut self,
        item: FnItem<'_>,
        signature: &crate::DeclaredSignature,
    ) {
        for (parameter, declared) in item.params().children().zip(&signature.parameters) {
            let lowered = declared.ty.lower(
                &mut self.solver,
                &self.file.origin(parameter.span(), OriginKind::Annotation),
                &BTreeMap::new(),
            );
            let ty = if let Some(annotation) = parameter.type_annotation() {
                self.solver.declared(
                    lowered,
                    &Origin::new(
                        self.file.id(annotation.span()),
                        annotation.annotation_span(),
                        OriginKind::Declaration,
                    )
                    .with_requirement(TypeRequirement {
                        span: annotation.annotation_span(),
                        ty: declared.ty.clone(),
                    }),
                )
            } else {
                lowered
            };
            let names = match parameter.kind() {
                ParamKind::Pos(pattern) => pattern.bindings(),
                ParamKind::Defaulted(named) => vec![named.name()],
            };
            for name in names {
                let binding_ty = if parameter.is_variadic() {
                    self.file.declarations.vector().cloned().map_or_else(
                        || self.error(parameter.span(), "variadic binding requires Vec"),
                        |vector| Ty::App(vector, vec![ty.clone()]),
                    )
                } else {
                    ty.clone()
                };
                self.bind(name, Completion::Value(binding_ty), parameter.is_mut());
            }
        }
    }
}
