//! Call checking matches arguments and records declaration-ordered call facts.
//!
//! The callee is checked and pending member accesses are settled before argument
//! expectations are selected. Arguments are checked from left to right.

use super::{
    Arg, Argument, Body, CallArgumentSlot, Completion, Expr, FuncCall, MemberObligationKind,
    OriginKind, Span, Ty,
};
use compose_syntax::ast::AstNode;

impl Body<'_, '_> {
    /// Resolve member access and enforce receiver capability before calling.
    pub(super) fn callee(&mut self, expr: Expr<'_>, call_span: Span) -> Completion {
        if let Expr::FieldAccess(access) = expr {
            let receiver_completion = self.expr(access.target());
            let Some(receiver) = receiver_completion.type_for_check().cloned() else {
                return Completion::NoNormalValue;
            };
            let receiver_completes = receiver_completion.completes_normally();
            let ty = self.defer_member(
                receiver,
                access.target().span(),
                access.field().span(),
                access.field().as_str().to_owned(),
                access.span(),
                MemberObligationKind::Method,
            );
            let completion = if receiver_completes {
                Completion::Value(ty)
            } else {
                Completion::UnreachableValue(ty)
            };
            self.solver
                .record_completion(self.file.id(access.span()), completion.clone());
            return completion;
        }
        if let Expr::PathAccess(path) = expr {
            return self.associated(path, call_span);
        }
        self.expr(expr)
    }

    /// Check the callee and arguments in source order before constraining the call.
    pub(super) fn call(&mut self, call: FuncCall<'_>) -> Completion {
        let call_site = match call.callee() {
            Expr::FieldAccess(access) => crate::CallSite {
                callee: access.field().span(),
                kind: crate::CallableKind::Method,
            },
            callee => crate::CallSite {
                callee: callee.span(),
                kind: crate::CallableKind::Function,
            },
        };
        let callee = self.callee(call.callee(), call.span());
        self.settle_obligations();
        let expected_parameters = callee.type_for_check().and_then(|ty| {
            if let Ty::Fn(parameters, _) = self.solver.head(ty) {
                Some(parameters.into_iter().collect::<Vec<_>>())
            } else {
                None
            }
        });
        let mut arguments = Vec::new();
        let mut all_types_available = callee.type_for_check().is_some();
        let mut completes_normally = callee.completes_normally();
        let argument_names: Vec<_> = call
            .args()
            .items()
            .map(|arg| match arg {
                Arg::Named(named) => Some(named.name().as_str().to_owned()),
                Arg::Pos(_) => None,
            })
            .collect();
        let matched = expected_parameters.as_ref().map(|parameters| {
            compose_typeinfo::semantic::match_arguments(parameters, &argument_names)
        });
        self.record_normalized_call(call, expected_parameters.as_deref(), matched.as_ref());
        let matching_failed = self.report_argument_match_failure(
            call,
            expected_parameters.as_deref(),
            &argument_names,
            matched.as_ref(),
        );
        for (index, supplied) in call.args().items().enumerate() {
            let expression = match supplied {
                Arg::Pos(expr) => expr,
                Arg::Named(named) => named.expr(),
            };
            let expected_type = matched
                .as_ref()
                .and_then(|matched| matched.as_ref().ok())
                .and_then(|indices| indices.get(index))
                .and_then(|parameter_slot| {
                    expected_parameters
                        .as_ref()
                        .and_then(|parameters| parameters.get(parameter_slot.index()))
                })
                .map(|parameter| &parameter.ty);
            let value = self.expr_expected(expression, expected_type);
            completes_normally &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                arguments.push(Argument {
                    name: argument_names[index].clone(),
                    ty: ty.clone(),
                    origin: self.file.origin(
                        supplied.span(),
                        OriginKind::argument(CallArgumentSlot::from_index(index)),
                    ),
                });
            } else {
                all_types_available = false;
            }
        }
        let Some(callee_ty) = callee.type_for_check() else {
            return Completion::NoNormalValue;
        };
        if !all_types_available {
            return Completion::NoNormalValue;
        }
        if matching_failed {
            return if let Ty::Fn(_, result) = self.solver.head(callee_ty) {
                Completion::Value(*result)
            } else {
                Completion::NoNormalValue
            };
        }
        let ty = self.solver.call(
            callee_ty,
            &arguments,
            &self
                .file
                .origin(call.span(), OriginKind::Call)
                .with_call_site(call_site),
        );
        if self.solver.head(&ty) == Ty::Never {
            Completion::UnreachableValue(Ty::Never)
        } else if completes_normally {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    pub(super) fn record_normalized_call(
        &mut self,
        call: FuncCall<'_>,
        parameters: Option<&[compose_typeinfo::FunctionParameter<Ty>]>,
        matched: Option<&Result<Vec<compose_typeinfo::FunctionParameterSlot>, String>>,
    ) {
        let (Some(parameters), Some(Ok(parameter_indices))) = (parameters, matched) else {
            return;
        };
        let mut normalized: Vec<_> = parameters
            .iter()
            .map(|parameter| match parameter.mode {
                compose_typeinfo::ParameterMode::Positional => None,
                compose_typeinfo::ParameterMode::Variadic => {
                    Some(crate::NormalizedArgument::Variadic(Vec::new()))
                }
                compose_typeinfo::ParameterMode::OptionalNamed => {
                    Some(crate::NormalizedArgument::Default)
                }
            })
            .collect();
        for (argument, parameter) in call.args().items().zip(parameter_indices) {
            let expression = match argument {
                Arg::Pos(expression) => self.file.id(expression.span()),
                Arg::Named(named) => self.file.id(named.expr().span()),
            };
            if let Some(crate::NormalizedArgument::Variadic(expressions)) =
                &mut normalized[parameter.index()]
            {
                expressions.push(expression);
            } else {
                normalized[parameter.index()] =
                    Some(crate::NormalizedArgument::Explicit(expression));
            }
        }
        if let Some(arguments) = normalized.into_iter().collect::<Option<Vec<_>>>() {
            self.normalized_calls.insert(
                self.file.id(call.span()),
                crate::NormalizedCall {
                    callee: self.file.id(call.callee().span()),
                    instantiation: self
                        .file
                        .id(if matches!(call.callee(), Expr::PathAccess(_)) {
                            call.span()
                        } else {
                            call.callee().span()
                        }),
                    receiver: if let Expr::FieldAccess(access) = call.callee() {
                        Some(self.file.id(access.target().span()))
                    } else {
                        None
                    },
                    arguments,
                },
            );
        }
    }

    pub(super) fn report_argument_match_failure(
        &mut self,
        call: FuncCall<'_>,
        parameters: Option<&[compose_typeinfo::FunctionParameter<Ty>]>,
        names: &[Option<String>],
        matched: Option<&Result<Vec<compose_typeinfo::FunctionParameterSlot>, String>>,
    ) -> bool {
        let Some(Err(message)) = matched else {
            return false;
        };
        let positional_only = parameters.is_some_and(|parameters| {
            parameters
                .iter()
                .all(|parameter| parameter.mode == compose_typeinfo::ParameterMode::Positional)
        });
        if positional_only && names.iter().all(Option::is_none) {
            return false;
        }
        self.file.error(call.args().span(), message.clone());
        true
    }
}
