//! Allocation and field initialization for class literals.

use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::Value;
use compose_library::diag::{At, SourceResult, bail};
use compose_library::foundations::scope::{Binding, BindingKind, Scope, Visibility};
use compose_library::foundations::types::func::{Closure, FuncType};
use compose_library::foundations::types::{ClassValue, Func, Type};
use compose_syntax::ast::{AstNode, ClassDecl, ClassLiteral, Expr, ImplBlock, ParamKind, Pattern};
use ecow::EcoString;
use std::collections::HashMap;

impl Eval for ClassDecl<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        eval_class_with_impls(self, vm, &[])
    }
}

pub(crate) fn eval_class_with_impls(
    class: ClassDecl<'_>,
    vm: &mut Machine,
    implementations: &[ImplBlock<'_>],
) -> SourceResult<Evaluated> {
    let name = class.name();
    let fields = class
        .fields()
        .map(|field| field.name().get().clone())
        .collect();
    let mut scope = Scope::new_lexical();
    for implementation in implementations {
        if implementation.interface().is_some() {
            continue;
        }
        let target = implementation.target().ident();
        let same = if vm.program_mode {
            vm.linked_symbols.get(&target.span()) == vm.linked_symbols.get(&name.span())
        } else {
            target.as_str() == name.as_str()
        };
        if !same {
            continue;
        }
        for method in implementation.methods() {
            if let Some(symbol) = vm.linked_symbols.get(&name.span()).copied() {
                vm.linked_owners.insert(method.span(), symbol);
            }
            let method_name = method.name();
            if scope.get(method_name.as_str()).is_some() {
                bail!(
                    method_name.span(),
                    "duplicate inherent member `{}`",
                    method_name.as_str()
                )
            }
            let receiver = method.params().children().next().is_some_and(|param| {
                matches!(
                    param.kind(),
                    ParamKind::Pos(Pattern::Single(Expr::Ident(ident)))
                        if ident.as_str() == "self" && param.type_annotation().is_none()
                )
            });
            let closure = Closure {
                type_arguments: Default::default(),
                name: Some(compose_library::diag::Spanned::new(
                    method_name.get().clone(),
                    method_name.span(),
                )),
                node: method.to_untyped().clone(),
                declarations: Vec::new(),
                num_pos_params: method
                    .params()
                    .children()
                    .filter(|param| matches!(param.kind(), ParamKind::Pos(_)))
                    .count(),
                captured: Scope::new_lexical(),
                func_type: if receiver {
                    FuncType::Method
                } else {
                    FuncType::Associated
                },
                owner: Some(name.get().clone()),
            };
            scope.bind(
                method_name.get().clone(),
                Binding::new(Func::from(closure), method_name.span())
                    .with_kind(BindingKind::Constant)
                    .with_visibility(if method.is_public() {
                        Visibility::Public
                    } else {
                        Visibility::Private
                    }),
            );
        }
    }
    let runtime_name = vm
        .linked_names
        .get(&name.span())
        .map_or_else(|| name.get().clone(), |name| name.as_str().into());
    let mut ty = Type::class_with_scope(runtime_name, fields, scope);
    if let Some(template) = vm
        .checked_interfaces
        .declarations
        .get(&name.span())
        .cloned()
    {
        ty = ty.with_application(template.clone());
        if let compose_typeinfo::TypeExpr::App(identity, _) = template {
            vm.checked_interfaces
                .type_values
                .insert(identity, ty.clone());
        }
    }
    vm.define(
        name,
        Value::Type(ty),
        BindingKind::Constant,
        Visibility::Private,
    )?;
    Ok(Evaluated::unit())
}

impl Eval for ClassLiteral<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let mut ty = self
            .target()
            .eval(vm)?
            .value
            .cast::<Type>()
            .at(self.target().span())?;
        if let Some(application) = vm.checked_interfaces.expressions.get(&self.span()) {
            ty = ty.with_application(vm.substitute_type(application));
        }
        let Some(declared_fields) = ty.class_fields() else {
            bail!(self.target().span(), "class literal requires a class type")
        };
        let declared_fields = declared_fields.to_vec();
        let mut fields: HashMap<EcoString, Value> = HashMap::new();
        let vm = &mut vm.temp_root_guard();

        for field in self.fields() {
            let name = field.name().get().clone();
            let value = field.value().eval(vm)?.value;
            vm.track_tmp_root(&value);
            if !declared_fields.contains(&name) {
                bail!(field.name().span(), "unknown field `{name}`")
            }
            if fields.insert(name.clone(), value).is_some() {
                bail!(field.name().span(), "duplicate field `{name}`")
            }
        }

        for name in &declared_fields {
            if !fields.contains_key(name) {
                bail!(self.span(), "missing field `{name}` in class literal")
            }
        }

        Ok(Evaluated::mutable(Value::Class(ClassValue::new(
            &mut vm.heap,
            ty,
            fields,
        ))))
    }
}
