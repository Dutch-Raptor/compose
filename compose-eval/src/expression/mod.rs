//! Expression evaluation dispatch and expression-specific implementations.

use crate::Eval;
use crate::vm::Machine;
use compose_library::diag::SourceResult;
use compose_syntax::ast::{AstNode, Expr};

mod array;
mod assignment;
mod atomic;
mod binary;
mod bindings;
mod block;
mod call;
mod captures_visitor;
mod class;
mod closure;
mod control_flow;
mod field_access;
mod index_access;
mod map;
mod match_expression;
mod parenthesized;
mod path_access;
mod pattern;
mod range;
mod unary;

use crate::evaluated::Evaluated;
pub(crate) use class::eval_class_with_impls;
pub(crate) use closure::define_functions;
pub use closure::eval_lambda;

pub(crate) fn define_items(
    node: &compose_syntax::SyntaxNode,
    vm: &mut Machine,
) -> SourceResult<()> {
    if !vm.program_mode {
        reject_unlinked_items(node)?;
    }
    let implementations: Vec<_> = node
        .children()
        .filter_map(|node| node.cast::<compose_syntax::ast::ImplBlock>())
        .collect();
    for class in node
        .children()
        .filter_map(|node| node.cast::<compose_syntax::ast::ClassDecl>())
    {
        eval_class_with_impls(class, vm, &implementations)?;
    }
    let functions: Vec<_> = node
        .children()
        .filter(|node| node.cast::<compose_syntax::ast::FnItem>().is_some())
        .cloned()
        .collect();
    closure::define_functions(&functions, vm)?;
    let nodes: Vec<_> = node.children().cloned().collect();
    define_interfaces(&nodes, vm)
}

pub(crate) fn reject_unlinked_items(node: &compose_syntax::SyntaxNode) -> SourceResult<()> {
    if matches!(
        node.kind(),
        compose_syntax::SyntaxKind::ModuleDecl | compose_syntax::SyntaxKind::UseDecl
    ) {
        compose_library::bail!(
            node.span(),
            "module/import declarations require program linking; standalone evaluation does not support them yet"
        );
    }
    for child in node.children() {
        reject_unlinked_items(child)?;
    }
    Ok(())
}

pub(crate) fn define_interfaces(
    nodes: &[compose_syntax::SyntaxNode],
    vm: &mut Machine,
) -> SourceResult<()> {
    use compose_library::Value;
    use compose_library::diag::At;
    use compose_library::foundations::scope::{Binding, BindingKind, Scope};
    use compose_library::foundations::types::func::{Closure, FuncType};
    use compose_library::foundations::types::{Func, Type};
    for node in nodes {
        if let Some(interface) = node.cast::<compose_syntax::ast::InterfaceDecl>() {
            let name = interface.name();
            let identity = vm
                .linked_names
                .get(&name.span())
                .cloned()
                .unwrap_or_else(|| name.as_str().into());
            vm.interface_specs.insert(
                identity.clone(),
                interface
                    .methods()
                    .filter(|m| !m.is_concrete())
                    .map(|m| m.name().as_str().into())
                    .collect(),
            );
            let mut ty = Type::class(identity.into(), vec![]);
            if let Some(template) = vm
                .checked_interfaces
                .declarations
                .get(&name.span())
                .cloned()
            {
                ty = ty.with_application(template.clone());
                if let compose_typeinfo::TypeExpr::App(identity, _) = &template {
                    vm.checked_interfaces
                        .type_values
                        .insert(identity.clone(), ty.clone());
                    let mut defaults = Scope::new_lexical();
                    for method in interface.methods().filter(|m| m.try_body().is_some()) {
                        let closure = interface_closure(method, Scope::new_lexical(), None);
                        defaults.bind(
                            method.name().get().clone(),
                            Binding::new(Value::Func(Func::from(closure)), method.span()),
                        );
                    }
                    vm.checked_interfaces
                        .defaults
                        .insert(identity.clone(), defaults);
                }
            }
            vm.bind(
                name.get().clone(),
                Binding::new(Value::Type(ty), name.span()).with_kind(BindingKind::Constant),
            );
        }
    }
    let mut captured = Scope::new_lexical();
    for scope in &vm.frames.top.scopes.stack {
        for (name, binding) in scope.bindings() {
            if matches!(binding.read(), Value::Func(_) | Value::Type(_)) {
                captured.bind(name.clone(), binding.clone());
            }
        }
    }
    for node in nodes {
        let Some(implementation) = node.cast::<compose_syntax::ast::ImplBlock>() else {
            continue;
        };
        let Some(interface) = implementation.interface() else {
            continue;
        };
        if let Some(index) = vm
            .checked_interfaces
            .sources
            .get(&implementation.span())
            .copied()
        {
            let target = vm.checked_interfaces.implementations[index].target.clone();
            let mut scope = Scope::new_lexical();
            for method in implementation.methods() {
                vm.checked_interfaces
                    .method_owners
                    .insert(method.span(), target.clone());
                let closure = interface_closure(
                    method,
                    captured.clone(),
                    Some(implementation.target().ident().get().clone()),
                );
                scope.bind(
                    method.name().get().clone(),
                    Binding::new(Value::Func(Func::from(closure)), method.span()),
                );
            }
            vm.checked_interfaces.scopes.insert(index, scope);
            continue;
        }
        let target_name = implementation.target().ident();
        let target = if let Some(value) = vm.linked_value(target_name.span()) {
            value
        } else {
            vm.get(target_name.as_str())
                .at(target_name.span())?
                .read()
                .clone()
        }
        .cast::<Type>()
        .at(target_name.span())?;
        let mut scope = Scope::new_lexical();
        for method in implementation.methods() {
            if let Some(symbol) = vm.linked_symbols.get(&target_name.span()).copied() {
                vm.linked_owners.insert(method.span(), symbol);
            }
            let name = method.name();
            let receiver = method.params().children().next().is_some_and(|p| {
                p.name().is_some_and(|n| n.as_str() == "self") && p.type_annotation().is_none()
            });
            let closure = Closure {
                type_arguments: Default::default(),
                node: method.to_untyped().clone(),
                declarations: vec![],
                num_pos_params: method.params().children().count(),
                name: Some(compose_library::diag::Spanned::new(
                    name.get().clone(),
                    name.span(),
                )),
                captured: captured.clone(),
                func_type: if receiver {
                    FuncType::Method
                } else {
                    FuncType::Associated
                },
                owner: Some(target_name.get().clone()),
            };
            scope.bind(
                name.get().clone(),
                Binding::new(Value::Func(Func::from(closure)), name.span())
                    .with_kind(BindingKind::Constant),
            );
        }
        let interface_name = match vm.linked_value(interface.ident().span()) {
            Some(Value::Type(ty)) => ty.name().to_string(),
            _ => interface.ident().as_str().into(),
        };
        vm.interface_witnesses.push((interface_name, target, scope));
    }
    Ok(())
}

fn interface_closure(
    method: compose_syntax::ast::FnItem<'_>,
    captured: compose_library::foundations::scope::Scope,
    owner: Option<ecow::EcoString>,
) -> compose_library::foundations::types::func::Closure {
    use compose_library::foundations::types::func::{Closure, FuncType};
    let receiver = method.params().children().next().is_some_and(|p| {
        p.name().is_some_and(|n| n.as_str() == "self") && p.type_annotation().is_none()
    });
    Closure {
        type_arguments: Default::default(),
        node: method.to_untyped().clone(),
        declarations: vec![],
        num_pos_params: method.params().children().count(),
        name: Some(compose_library::diag::Spanned::new(
            method.name().get().clone(),
            method.name().span(),
        )),
        captured,
        func_type: if receiver {
            FuncType::Method
        } else {
            FuncType::Associated
        },
        owner,
    }
}

pub(crate) fn coerce_annotation(
    value: compose_library::Value,
    annotation: Option<compose_syntax::ast::ty::Type<'_>>,
    span: compose_syntax::Span,
    vm: &mut Machine,
) -> SourceResult<compose_library::Value> {
    use compose_library::Vm;
    let Some(annotation) = annotation else {
        return Ok(value);
    };
    if let compose_syntax::ast::ty::TypeForm::Named { name, arguments } = annotation.form() {
        let identity = match vm.linked_value(name.span()) {
            Some(compose_library::Value::Type(ty)) => ty.name().to_string(),
            _ => name.as_str().into(),
        };
        if arguments.is_none() && vm.interface_specs.contains_key(&identity) {
            return vm.coerce_interface(value, &identity, span);
        }
        if name.as_str() == "Vec" {
            if let (Some(arguments), compose_library::Value::Vec(vector)) = (arguments, &value) {
                let element = arguments.items().next();
                if element.is_some_and(|t| {
                    let identity = match vm.linked_value(t.ident().span()) {
                        Some(compose_library::Value::Type(ty)) => ty.name().to_string(),
                        _ => t.ident().as_str().into(),
                    };
                    vm.interface_specs.contains_key(&identity)
                }) {
                    let values = vector.heap_ref().get_unwrap(&vm.heap).to_vec();
                    let values = values
                        .into_iter()
                        .map(|v| coerce_annotation(v, element, span, vm))
                        .collect::<SourceResult<Vec<_>>>()?;
                    return Ok(compose_library::Value::Vec(
                        compose_library::foundations::types::VecValue::from(&mut vm.heap, values),
                    ));
                }
            }
        }
    }
    Ok(value)
}

impl Eval for Expr<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let span = self.span();
        let mut v = match self {
            Expr::Int(i) => i.eval(vm),
            Expr::Binary(b) => b.eval(vm),
            Expr::Ident(i) => i.eval(vm),
            Expr::CodeBlock(c) => c.eval(vm),
            Expr::Unit(_) => Ok(Evaluated::unit()),
            Expr::Str(s) => s.eval(vm),
            Expr::Unary(u) => u.eval(vm),
            Expr::Bool(b) => b.eval(vm),
            Expr::FuncCall(f) => f.eval(vm),
            Expr::FieldAccess(f) => f.eval(vm),
            Expr::PathAccess(p) => p.eval(vm),
            Expr::Parenthesized(p) => p.eval(vm),
            Expr::Conditional(c) => c.eval(vm),
            Expr::WhileLoop(w) => w.eval(vm),
            Expr::ForLoop(f) => f.eval(vm),
            Expr::Array(a) => a.eval(vm),
            Expr::Range(r) => r.eval(vm),
            Expr::Map(m) => m.eval(vm),
            Expr::Lambda(l) => l.eval(vm),
            Expr::IndexAccess(i) => i.eval(vm),
            Expr::MatchExpression(m) => m.eval(vm),
            Expr::IsExpression(i) => i.eval(vm),
            Expr::ClassLiteral(class) => class.eval(vm),
            Expr::QualifiedType(qualified) => {
                compose_library::bail!(
                    qualified.span(),
                    "type qualification requires a checked member selection"
                )
            }
        }?
        .spanned(span);

        if let Some(interface) = vm.coercions.get(&span).cloned() {
            use compose_library::Vm;
            if vm.flow.is_none() {
                if let Some(evidence) = vm.checked_interfaces.evidence.get(&span).and_then(|items| items.iter().find(|e| matches!(&e.interface, compose_typeinfo::TypeExpr::App(name,_) if name.to_string() == interface))).cloned() {
                    v.value = vm.coerce_checked(v.value,&evidence,span)?;
                } else {
                    v.value = vm.coerce_interface(v.value, &interface, span)?;
                }
            }
        }

        Ok(v)
    }
}
