//! Closure creation and invocation with captured binding snapshots.

use crate::evaluated::{Evaluated, ValueEvaluatedExtensions};
use crate::expression::captures_visitor::CapturesVisitor;
use crate::expression::pattern::{PatternContext, PatternMatchResult, destructure_pattern};
use crate::vm::{FlowEvent, TrackedContainer};
use crate::{Eval, Machine};
use compose_library::Value;
use compose_library::diag::{IntoSourceDiagnostic, SourceResult, Spanned, bail};
use compose_library::foundations::args::Args;
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::scope::{Binding, BindingKind, Scope, Visibility};
use compose_library::foundations::types::Func;
use compose_library::foundations::types::func::{Closure, FuncType};
use compose_syntax::ast::{AstNode, Expr, Ident, Param, ParamKind, Pattern};
use compose_syntax::{Label, ast};
use ecow::eco_vec;

impl Eval for ast::Lambda<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let vm = &mut vm.temp_root_guard();

        let captures = {
            let mut visitor = CapturesVisitor::new(
                &vm.frames.top.scopes,
                Some(vm.engine.world.library()),
                &Scope::new_lexical(),
            );
            visitor.ignore_linked(&vm.linked_symbols);
            visitor.visit_lambda(self);
            visitor.finish()
        };

        // Captures are immutable binding snapshots. Cloning a value preserves the
        // identity of reference-like values such as boxes and class instances.
        let mut captured = Scope::new_lexical();
        for (name, span) in captures {
            let binding = vm
                .get(&name)
                .map_err(|error| eco_vec![error.into_source_diagnostic(span)])?
                .clone();
            let value = binding.read_checked(span, vm.sink_mut()).clone();
            captured.bind(
                name,
                Binding::new(value, span).with_kind(BindingKind::Immutable { first_assign: None }),
            );
        }

        let closure = Closure {
            type_arguments: vm.frames.top.type_parameters.clone(),
            name: None,
            node: self.to_untyped().clone(),
            declarations: Vec::new(),
            num_pos_params: self
                .params()
                .children()
                .filter(|p| matches!(p.kind(), ast::ParamKind::Pos(_)))
                .count(),
            captured,
            func_type: FuncType::Method,
            owner: None,
        };

        Ok(Func::from(closure)
            .into_value()
            .spanned(self.span())
            .mutable())
    }
}

fn define(
    vm: &mut Machine,
    ident: Ident,
    Spanned { value, span }: Spanned<Value>,
    param: Param,
) -> SourceResult<()> {
    if param.is_ref() && !value.is_box() {
        bail!(
            ident.span(),
            "cannot take a reference to a value type. consider boxing it first with `box::new(value)`"
        );
    }
    if !param.is_ref() && value.is_box() {
        bail!(span, "Cannot bind a box value to a non-reference parameter";
            label_message: "this parameter is a boxed value";
            label: Label::primary(ident.span(), "this parameter is declared as an owned value");
            note: "passing a reference type (like `box`) into an owned parameter is not allowed";
            hint: "if the parameter intends to modify the original value, mark the parameter as `ref mut`";
            hint: "if you want to pass the value by ownership, use `.clone_inner()` to create a new copy";
        );
    }

    let kind = if param.is_mut() {
        BindingKind::ParamMut
    } else {
        BindingKind::Param
    };
    vm.define(ident, value, kind, Visibility::Private)?;

    Ok(())
}

//noinspection RsUnnecessaryQualifications - False Positive
pub fn eval_lambda(closure: &Closure, vm: &mut Machine, args: Args) -> SourceResult<Value> {
    let vm = &mut vm.temp_root_guard();
    let (params, statements): (Vec<_>, Vec<_>) =
        if let Some(ast_closure) = closure.node.cast::<ast::Lambda>() {
            (
                ast_closure.params().children().collect(),
                ast_closure.statements().collect(),
            )
        } else {
            let item = closure
                .node
                .cast::<ast::FnItem>()
                .expect("closure is a lambda or function item");
            (
                item.params().children().collect(),
                item.body().statements().collect(),
            )
        };
    let owner = vm
        .checked_interfaces
        .method_owners
        .get(&closure.node.span())
        .and_then(|target| {
            vm.runtime_type(&compose_typeinfo::coherence::substitute(
                target,
                &closure.type_arguments,
            ))
        })
        .map(Value::Type)
        .or_else(|| vm.linked_owner(closure.node.span()))
        .or_else(|| {
            closure
                .owner
                .as_deref()
                .and_then(|name| vm.get(name).ok())
                .map(|binding| binding.read().clone())
        });
    let parameters: Vec<_> = params
        .iter()
        .map(|p| {
            let name = p.name().map(|name| name.as_str().to_owned());
            match p.kind() {
                ParamKind::Named(_) => {
                    compose_typeinfo::FunctionParameter::optional(name.expect("named"), ())
                }
                _ if p.is_variadic() => compose_typeinfo::FunctionParameter::variadic(name, ()),
                _ => compose_typeinfo::FunctionParameter::new(name, ()),
            }
        })
        .collect();
    if let Err(message) = compose_typeinfo::semantic::match_arguments(
        &parameters,
        &args
            .items
            .iter()
            .map(|arg| arg.name.clone())
            .collect::<Vec<_>>(),
    ) {
        bail!(args.span, "{message}");
    }

    // Make sure a gc round is aware that the args are reachable
    vm.track_tmp_root(&args);

    let result = vm
        .with_frame(move |vm| {
            vm.frames.top.type_parameters = closure.type_arguments.clone();
            let mut args = args;
            if let Some(Spanned { value, span }) = &closure.name {
                vm.try_bind(
                    value.clone(),
                    Binding::new(Func::from(closure.clone()), *span),
                )?;
            }

            for (k, v) in closure.captured.bindings() {
                vm.bind(k.clone(), v.clone());
            }
            if let Some(owner) = owner {
                vm.bind(
                    "Self".into(),
                    Binding::new(owner, closure.node.span())
                        .with_kind(BindingKind::Constant)
                        .with_visibility(Visibility::Private),
                );
            }

            define_functions(&closure.declarations, vm)?;
            // Evaluate defaults before introducing any of this callable's parameters.
            let mut values = Vec::new();
            for p in &params {
                let mut value = if p.is_variadic() {
                    let elements: Vec<Value> = args.all()?;
                    let elements = elements
                        .into_iter()
                        .map(|v| super::coerce_annotation(v, p.type_annotation(), p.span(), vm))
                        .collect::<SourceResult<Vec<_>>>()?;
                    Spanned::new(
                        Value::Vec(compose_library::foundations::types::VecValue::from(
                            &mut vm.heap,
                            elements,
                        )),
                        p.span(),
                    )
                } else if let ParamKind::Named(named) = p.kind() {
                    match args.named::<Spanned<Value>>(named.name().as_str())? {
                        Some(value) => value,
                        None => Spanned::new(named.expr().eval(vm)?.value, named.expr().span()),
                    }
                } else {
                    args.expect::<Spanned<Value>>(
                        p.name().map_or("parameter", |name| name.as_str()),
                    )?
                };
                if !p.is_variadic() {
                    value.value =
                        super::coerce_annotation(value.value, p.type_annotation(), value.span, vm)?;
                }
                vm.track_tmp_root(&value.value);
                values.push(value);
            }
            args.finish()?;
            for (p, value) in params.into_iter().zip(values) {
                match p.kind() {
                    ast::ParamKind::Pos(pattern) => match pattern {
                        Pattern::Single(Expr::Ident(ident)) => {
                            define(vm, ident, value, p)?;
                        }
                        pattern => {
                            let v = value.value;
                            let binding_kind = match p.is_mut() {
                                false => BindingKind::Param,
                                true => BindingKind::ParamMut,
                            };

                            match destructure_pattern(
                                vm,
                                pattern,
                                v,
                                PatternContext::Parameter,
                                binding_kind,
                                Visibility::Private,
                            )? {
                                PatternMatchResult::NotMatched(err) => bail!(err),
                                PatternMatchResult::Matched => {}
                            }
                        }
                    },
                    ast::ParamKind::Named(named) => {
                        let name = named.name();
                        define(vm, name, value, p)?;
                    }
                }
            }

            // Ensure all args have been used
            let mut output = Value::unit();
            let body_node = closure
                .node
                .cast::<ast::FnItem>()
                .map(|item| item.body().to_untyped())
                .unwrap_or(&closure.node);
            super::define_items(body_node, vm)?;
            let discarded: Vec<_> = ast::code_statements(body_node)
                .iter()
                .map(|entry| entry.discarded)
                .collect();
            for (index, statement) in statements.into_iter().enumerate() {
                output = statement.eval(vm)?.value;
                match &vm.flow {
                    None => {}
                    Some(FlowEvent::Return(_, Some(explicit))) => {
                        let explicit = explicit.clone();
                        vm.flow = None;
                        let annotation = closure
                            .node
                            .cast::<ast::FnItem>()
                            .and_then(|item| item.return_type());
                        return super::coerce_annotation(
                            explicit,
                            annotation,
                            closure.node.span(),
                            vm,
                        );
                    }
                    Some(FlowEvent::Return(_, None)) => {
                        vm.flow = None;
                        return Ok(Value::unit());
                    }
                    Some(other) => bail!(other.forbidden()),
                }
                if discarded.get(index).copied().unwrap_or(false) {
                    output = Value::unit();
                }
            }

            let annotation = closure
                .node
                .cast::<ast::FnItem>()
                .and_then(|item| item.return_type());
            super::coerce_annotation(output, annotation, closure.node.span(), vm)
        })
        .track_tmp_root(vm);

    vm.maybe_gc();

    result
}

pub(crate) fn define_functions(
    nodes: &[compose_syntax::SyntaxNode],
    vm: &mut Machine,
) -> SourceResult<()> {
    let sibling_names: std::collections::HashSet<_> = nodes
        .iter()
        .filter_map(|node| node.cast::<ast::FnItem>())
        .map(|item| item.name().get().clone())
        .collect();
    let mut captured = Scope::new_lexical();
    for scope in &vm.frames.top.scopes.stack {
        for (name, binding) in scope.bindings() {
            if !sibling_names.contains(name)
                && matches!(binding.read(), Value::Type(_) | Value::Func(_))
            {
                captured.bind(name.clone(), binding.clone());
            }
        }
    }
    for node in nodes {
        let Some(item) = node.cast::<ast::FnItem>() else {
            continue;
        };
        let name = item.name();
        let closure = Closure {
            type_arguments: Default::default(),
            node: node.clone(),
            declarations: nodes.to_vec(),
            num_pos_params: item
                .params()
                .children()
                .filter(|p| matches!(p.kind(), ParamKind::Pos(_)) && !p.is_variadic())
                .count(),
            name: Some(Spanned::new(name.get().clone(), name.span())),
            captured: captured.clone(),
            func_type: FuncType::Associated,
            owner: None,
        };
        vm.bind(
            name.get().clone(),
            Binding::new(Func::from(closure), name.span())
                .with_kind(BindingKind::Constant)
                .with_visibility(if item.is_public() {
                    Visibility::Public
                } else {
                    Visibility::Private
                }),
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use crate::test::*;

    #[test]
    fn capturing() {
        assert_eval(
            r#"
            let a = 10;
            let f = { => a + 1 };
            assert((f()) == (11));
        "#,
        );

        assert_eval(
            r#"
            let mut value = 1;
            let snapshot = { => value };
            value = 2;
            assert((snapshot()) == (1));
        "#,
        );

        assert_eval(
            r#"
            class Counter { value: Int }
            let a = Counter { value: 5 };
            let f = { =>
                a.value += 1;
                a.value
            };
            assert((f()) == (6));
        "#,
        );

        assert_eval(
            r#"
            let a = 2;
            let b = 3;
            let f = { => a * b };
            assert((f()) == (6));
        "#,
        );

        assert_eval(
            r#"
            class Name { value: String }
            let name = Name { value: "Alice" };
            let age = 30;
            let show = { =>
                name.value
            };
            assert((show()) == ("Alice"));
            name.value = "Bob";
            assert((show()) == ("Bob"));
        "#,
        );
    }
}
