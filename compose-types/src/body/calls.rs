//! Call checking matches arguments and records declaration-ordered call facts.
//!
//! The callee is checked and pending member accesses are settled before argument
//! expectations are selected. Arguments are checked from left to right.

use super::Body;
use crate::{Argument, CallArgumentSlot, Completion, OriginKind, Ty};
use compose_syntax::Span;
use compose_syntax::ast::{Arg, AstNode, Expr, FuncCall};

impl Body<'_, '_> {
    /// `callee` checks a callable expression, requesting deferred instance-method lookup.
    /// Method requests return a provisional bound callable so argument checking
    /// can continue before the receiver becomes known.
    fn callee(&mut self, expr: Expr<'_>, call_span: Span) -> Completion {
        if let Expr::FieldAccess(access) = expr {
            let receiver_completion = self.expr(access.target());
            if access.try_field().is_none() {
                return Completion::Value(self.syntax_error_in(access.to_untyped()));
            }
            let Some(receiver) = receiver_completion.type_for_check().cloned() else {
                return Completion::NoNormalValue;
            };
            let receiver_completes = receiver_completion.completes_normally();
            let ty = self.members.method(
                &mut self.solver,
                receiver,
                access,
                self.file.origin(access.span(), OriginKind::Definition),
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

    /// `call` checks the callee and arguments in semantic source order.
    /// Member accesses are settled before selecting argument expectations.
    /// Successful matching supplies both contextual types and normalized call facts.
    pub(super) fn call(&mut self, call: FuncCall<'_>) -> Completion {
        let call_site = match call.callee() {
            Expr::FieldAccess(access) => crate::CallSite {
                callee: access
                    .try_field()
                    .map_or_else(|| access.span(), |field| field.span()),
                kind: crate::CallableKind::Method,
            },
            callee => crate::CallSite {
                callee: callee.span(),
                kind: crate::CallableKind::Function,
            },
        };
        let callee = self.callee(call.callee(), call.span());
        self.settle_obligations();
        let plan = CallPlan::new(call, &callee, &self.solver);
        let mut arguments = Vec::new();
        let mut all_types_available = callee.type_for_check().is_some();
        let mut completes_normally = callee.completes_normally();
        if let Some(normalized) = plan.normalized(call, self.file) {
            self.normalized_calls
                .insert(self.file.id(call.span()), normalized);
        }
        let matching_failed = if let Some(message) = plan.match_error() {
            // A broken argument list has no reliable arity; its syntax error stands for it.
            if !call.args().to_untyped().has_errors() {
                self.file.error(call.args().span(), message);
            }
            true
        } else {
            false
        };
        for (index, supplied) in call.args().items().enumerate() {
            let expression = match supplied {
                Arg::Pos(expr) => expr,
                Arg::Named(named) => named.expr(),
            };
            let slot = CallArgumentSlot::from_index(index);
            let value = self.expr_expected(expression, plan.expected_type(slot));
            completes_normally &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                arguments.push(Argument {
                    name: plan.name(slot).map(str::to_owned),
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
        if let Some(ty) = self.broken_call(call, callee_ty, arguments.len()) {
            return if completes_normally {
                Completion::Value(ty)
            } else {
                Completion::UnreachableValue(ty)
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
}

impl Body<'_, '_> {
    /// `broken_call` types a call whose argument list has a syntax error and no longer
    /// shows the callee's arity, returning `None` when the call can be checked normally.
    ///
    /// A broken list that still supplies as many arguments as the callee takes is
    /// checked as written. Otherwise the arguments constrain nothing beyond the
    /// expectations already applied, the call has the callee's result, and whatever
    /// the arguments would have inferred is excused by the syntax error.
    fn broken_call(&mut self, call: FuncCall<'_>, callee: &Ty, supplied: usize) -> Option<Ty> {
        let args = call.args().to_untyped();
        if !args.has_errors() {
            return None;
        }
        let head = self.solver.head(callee);
        if let Ty::Fn(parameters, _) = &head
            && parameters.len() == supplied
        {
            return None;
        }
        let cause = self.file.syntax_cause(args, "expected an argument");
        self.solver.excuse(callee, cause);
        Some(match head {
            Ty::Fn(_, result) => *result,
            _ => self
                .solver
                .import_error(cause, self.file.origin(call.span(), OriginKind::Call)),
        })
    }
}

/// `CallPlan` retains one argument match for expectations and normalized call facts.
///
/// Construction matches only an available callable shape. Unknown callees keep
/// their authored argument names while leaving expectations and normalization absent.
struct CallPlan {
    /// Optional names in the call's authored argument order.
    names: Vec<Option<String>>,
    /// Matching decision for the callable shape available when the call began.
    callable: Option<MatchedCallable>,
}

/// `MatchedCallable` retains declared parameters and the matching decision for one call.
struct MatchedCallable {
    /// Declared slots used to supply contextual argument types.
    parameters: Vec<compose_typeinfo::FunctionParameter<Ty>>,
    /// One parameter slot per authored argument, or the rejected matching reason.
    slots: Result<Vec<compose_typeinfo::FunctionParameterSlot>, String>,
}

impl CallPlan {
    /// `new` matches authored names against the currently available callable shape.
    fn new(call: FuncCall<'_>, callee: &Completion, solver: &crate::TypeResolver) -> Self {
        let names: Vec<_> = call
            .args()
            .items()
            .map(|arg| match arg {
                Arg::Named(named) => Some(named.name().as_str().to_owned()),
                Arg::Pos(_) => None,
            })
            .collect();
        let callable = callee.type_for_check().and_then(|ty| {
            let Ty::Fn(parameters, _) = solver.head(ty) else {
                return None;
            };
            let slots = compose_typeinfo::semantic::match_arguments(&parameters, &names);
            Some(MatchedCallable { parameters, slots })
        });
        Self { names, callable }
    }

    /// `name` returns an authored name or None for a positional argument.
    fn name(&self, slot: CallArgumentSlot) -> Option<&str> {
        self.names
            .get(slot.index())
            .and_then(|name| name.as_deref())
    }

    /// `expected_type` returns the parameter expectation for a successfully matched argument.
    fn expected_type(&self, slot: CallArgumentSlot) -> Option<&Ty> {
        let callable = self.callable.as_ref()?;
        let parameter = callable.slots.as_ref().ok()?.get(slot.index())?;
        callable
            .parameters
            .get(parameter.index())
            .map(|parameter| &parameter.ty)
    }

    /// `match_error` returns named-argument errors requiring a frontend diagnostic.
    ///
    /// Positional count errors remain available to the equality solver's arity
    /// diagnostic, preserving its result type and call-site context.
    fn match_error(&self) -> Option<&str> {
        let callable = self.callable.as_ref()?;
        let Err(message) = &callable.slots else {
            return None;
        };
        let positional_only = callable
            .parameters
            .iter()
            .all(|parameter| parameter.mode == compose_typeinfo::ParameterMode::Positional);
        if positional_only && self.names.iter().all(Option::is_none) {
            None
        } else {
            Some(message)
        }
    }

    /// `normalized` returns declaration-ordered arguments for a successfully matched call.
    fn normalized(
        &self,
        call: FuncCall<'_>,
        file: &crate::check::Checker<'_>,
    ) -> Option<crate::NormalizedCall> {
        let callable = self.callable.as_ref()?;
        let matched = callable.slots.as_ref().ok()?;
        let mut normalized: Vec<_> = callable
            .parameters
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
        for (argument, parameter) in call.args().items().zip(matched) {
            let expression = match argument {
                Arg::Pos(expression) => file.id(expression.span()),
                Arg::Named(named) => file.id(named.expr().span()),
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
        let arguments = normalized.into_iter().collect::<Option<Vec<_>>>()?;
        Some(crate::NormalizedCall {
            callee: file.id(call.callee().span()),
            instantiation: file.id(if matches!(call.callee(), Expr::PathAccess(_)) {
                call.span()
            } else {
                call.callee().span()
            }),
            receiver: if let Expr::FieldAccess(access) = call.callee() {
                Some(file.id(access.target().span()))
            } else {
                None
            },
            arguments,
        })
    }
}
