//! Callable selection, argument evaluation, and invocation.

use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::Value;
use compose_library::diag::{At, SourceResult, Spanned, Trace, TracePoint, bail};
use compose_library::foundations::args::{Arg, Args};
use compose_library::foundations::scope::{NativeScope, UnboundItem};
use compose_library::foundations::types::{Func, Type};
use compose_syntax::ast::AstNode;
use compose_syntax::{Span, ast};
use ecow::{EcoString, EcoVec};
use extension_traits::extension;

impl Eval for ast::FuncCall<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let callee_span = self.callee().span();

        let (callee, args) = self.eval_callee_and_args(vm)?;

        let func = callee.value.cast::<Func>().at(callee_span)?;

        func.call(vm, args)
            .map_err(|mut errors| {
                for error in errors.make_mut() {
                    if error.span.is_detached() {
                        error.span = self.span();
                    }
                }
                errors
            })
            .map(Evaluated::mutable)
            .trace(
                || TracePoint::Call(func.name().map(EcoString::from)),
                self.span(),
            )
    }
}

#[extension(trait FuncCallExt)]
impl ast::FuncCall<'_> {
    fn eval_callee_and_args(&self, vm: &mut Machine) -> SourceResult<(Evaluated, Args)> {
        if let ast::Expr::FieldAccess(field_access) = self.callee() {
            self.eval_method_call(&field_access, vm)
        } else {
            self.eval_regular_call(vm)
        }
    }

    fn eval_method_call(
        &self,
        field_access: &ast::FieldAccess,
        vm: &mut Machine,
    ) -> SourceResult<(Evaluated, Args)> {
        let vm = &mut vm.temp_root_guard();
        let target_expr = field_access.target();
        let field = field_access.field();

        let target = target_expr.eval(vm)?;
        vm.track_tmp_root(&target.value);
        if let Some(evidence) = vm.dispatch_evidence(field_access.span()) {
            let callee = if let Value::Interface(value) = &target.value {
                if evidence.mode == compose_typeinfo::EvidenceMode::Dynamic
                    && value.ty.application() == Some(&vm.substitute_type(&evidence.interface))
                {
                    value
                        .ty
                        .scope()
                        .get(field.as_str())
                        .map(|b| b.read().clone())
                        .ok_or_else(|| {
                            ecow::eco_vec![compose_library::diag::error!(
                                field.span(),
                                "concrete members are unavailable on this interface value"
                            )]
                        })?
                } else {
                    vm.selected_member(&evidence, field.as_str(), field_access.span())?
                }
            } else {
                vm.selected_member(&evidence, field.as_str(), field_access.span())?
            };
            let mut args = self.args().eval(vm)?;
            let receiver = match target.value {
                Value::Interface(value)
                    if evidence.mode == compose_typeinfo::EvidenceMode::Dynamic
                        && value.ty.application()
                            == Some(&vm.substitute_type(&evidence.interface)) =>
                {
                    value.value
                }
                value => value,
            };
            args.insert(0, target_expr.span(), receiver);
            return Ok((Evaluated::new(callee, target.mutable), args));
        }

        let callee_binding = {
            let target_type = target.value.ty();
            let selected_interface = vm
                .interface_dispatch
                .get(&field_access.span())
                .or_else(|| vm.interface_dispatch.get(&field.span()));
            let selected = selected_interface.and_then(|interface| {
                vm.interface_witnesses
                    .iter()
                    .rev()
                    .find(|(i, ty, _)| i == interface && ty == &target_type)
                    .and_then(|(_, _, scope)| scope.get(field.as_str()))
                    .cloned()
            });
            let res = target_type.scope().try_get(&field);

            if let Some(binding) = selected {
                binding
            } else {
                match res {
                    Ok(binding) => binding.clone(),
                    Err(err) => {
                        let witnesses: Vec<_> = vm
                            .interface_witnesses
                            .iter()
                            .filter(|(_, ty, _)| ty == &target_type)
                            .filter_map(|(_, _, scope)| scope.get(field.as_str()).cloned())
                            .collect();
                        if witnesses.len() > 1 {
                            bail!(
                                field.span(),
                                "ambiguous interface method `{}`",
                                field.as_str()
                            );
                        }
                        if let Some(binding) = witnesses.into_iter().next() {
                            binding
                        } else {
                            let value_scope = Value::scope();
                            match value_scope.try_get(&field) {
                                Ok(binding) => binding.clone(),
                                Err(mut err2) => {
                                    err2.possible_misspellings.extend(err.possible_misspellings);
                                    return Err(err2.with_item(UnboundItem::FieldOrMethod(Some(
                                        target.value.ty().name().into(),
                                    ))))
                                    .at(field.span());
                                }
                            }
                        }
                    }
                }
            }
        };
        let callee = callee_binding
            .read_checked(target_expr.span(), vm.sink_mut())
            .clone();

        let target_ty = target.value.ty();
        if let Value::Func(func) = &callee {
            if func.is_associated_function() {
                return err_call_associated_function_as_method(
                    &target_ty,
                    field.as_str(),
                    field.span(),
                );
            }
        }

        let mut args = self.args().eval(vm)?;
        let receiver = match target.value {
            Value::Interface(v) => v.value,
            value => value,
        };
        args.insert(0, target_expr.span(), receiver);

        Ok((Evaluated::new(callee, target.mutable), args))
    }

    fn eval_regular_call(&self, vm: &mut Machine) -> SourceResult<(Evaluated, Args)> {
        let vm = &mut vm.temp_root_guard();
        if let ast::Expr::PathAccess(path) = self.callee() {
            if let Some(evidence) = vm.dispatch_evidence(self.span()) {
                let callee = vm.selected_member(&evidence, path.member().as_str(), self.span())?;
                let args = self.args().eval(vm)?.spanned(self.span());
                return Ok((Evaluated::new(callee, false), args));
            }
        }
        let mut callee = self.callee().eval(vm)?;
        callee.value = vm.specialize(callee.value, self.span());
        vm.track_tmp_root(&callee.value);
        let args = self.args().eval(vm)?.spanned(self.span());
        Ok((callee, args))
    }
}

fn err_call_associated_function_as_method<T>(
    target_ty: &Type,
    field: &str,
    span: Span,
) -> SourceResult<T> {
    bail!(
        span,
        "cannot call associated function `{}::{}` as a method", target_ty.name(), field;
        label_message: "not a method on `{}`", target_ty.name();
        note: "`{}` is an associated function of `{}`, not a method", field, target_ty.name();
        hint: "use path syntax instead: `{}::{}(args)`", target_ty.name(), field;
    )
}

#[extension(trait EvalArgs)]
impl ast::Args<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Args> {
        let vm = &mut vm.temp_root_guard();
        let mut items = EcoVec::with_capacity(self.items().count());

        for arg in self.items() {
            let span = arg.span();
            match arg {
                ast::Arg::Pos(expr) => {
                    let evaluated = expr.eval(vm)?;
                    items.push(Arg {
                        span,
                        name: None,
                        value: Spanned::new(evaluated.value, expr.span()),
                    });
                }
                ast::Arg::Named(named) => items.push(Arg {
                    span,
                    name: Some(named.name().get().into()),
                    value: Spanned::new(named.expr().eval(vm)?.value, named.expr().span()),
                }),
            }
            vm.track_tmp_root(&items.last().expect("evaluated argument").value.value);
        }

        // Do not assign a span here, we want to assign the span at the callsite (the whole call)
        Ok(Args {
            span: Span::detached(),
            items,
        })
    }
}
