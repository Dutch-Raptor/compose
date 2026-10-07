//! Typed interface selection consumes checker output rather than payload names.
use super::Machine;
use compose_library::Value;
use compose_library::diag::{SourceResult, bail};
use compose_library::foundations::scope::{Binding, Scope};
use compose_library::foundations::types::func::FuncKind;
use compose_library::foundations::types::{Func, Type};
use compose_syntax::Span;
use compose_typeinfo::semantic::DeclaredType as T;
use compose_typeinfo::{
    EvidenceMode, InterfaceImplementation, SymbolId, TypeName, TypeParameterId,
};
use std::collections::{BTreeMap, HashMap};

#[derive(Clone, Debug)]
pub(crate) struct Evidence {
    pub target: T,
    pub interface: T,
    pub mode: EvidenceMode,
    pub implementation: Option<usize>,
}

#[derive(Default, Debug)]
pub(crate) struct CheckedInterfaces {
    pub interface_self: HashMap<TypeName, TypeParameterId>,
    pub interface_parameters: HashMap<TypeName, Vec<TypeParameterId>>,
    pub implementations: Vec<InterfaceImplementation>,
    pub sources: BTreeMap<Span, usize>,
    pub scopes: HashMap<usize, Scope>,
    pub defaults: HashMap<TypeName, Scope>,
    pub type_values: HashMap<TypeName, Type>,
    pub declarations: HashMap<Span, T>,
    pub symbols: HashMap<Span, SymbolId>,
    pub expressions: HashMap<Span, T>,
    pub instantiations: HashMap<Span, BTreeMap<TypeParameterId, T>>,
    pub callable_parameters: HashMap<Span, Vec<TypeParameterId>>,
    pub evidence: HashMap<Span, Vec<Evidence>>,
    pub method_owners: HashMap<Span, T>,
}

fn portable(ty: &compose_types::Type) -> Option<T> {
    if !ty.unknown_paths(|_| true).is_empty() {
        return None;
    }
    Some(ty.map_leaves(&mut |v| match *v {}, &mut |_| unreachable!("known type")))
}

impl Machine<'_> {
    pub(crate) fn load_checked_interfaces(&mut self, report: &compose_types::FileCheckResult) {
        if !report.is_valid() {
            return;
        }
        let checked = &mut self.checked_interfaces;
        checked.scopes = self
            .engine
            .world
            .library()
            .implementation_scopes
            .iter()
            .map(|(i, s)| (*i, s.clone()))
            .collect();
        checked.interface_self = report.declarations.interface_self.clone();
        for ty in report.declarations.type_templates.values() {
            if let compose_types::DeclaredType::App(identity, args) = ty {
                checked.interface_parameters.insert(
                    identity.clone(),
                    args.iter()
                        .filter_map(|t| match t {
                            compose_types::DeclaredType::Param(id) => Some(*id),
                            _ => None,
                        })
                        .collect(),
                );
            }
        }
        checked.implementations = report
            .declarations
            .implementations
            .iter()
            .filter_map(|i| {
                // Invalid source annotations never become unchecked runtime declarations.
                let known = |ty: &compose_types::DeclaredType| {
                    !matches!(ty, compose_types::DeclaredType::Unknown(_))
                };
                if !known(&i.target) || !known(&i.interface) {
                    return None;
                }
                let lift = |ty: &compose_types::DeclaredType| {
                    ty.map_leaves(&mut |v| match *v {}, &mut |_| {
                        unreachable!("checked declaration")
                    })
                };
                Some(InterfaceImplementation {
                    target: lift(&i.target),
                    interface: lift(&i.interface),
                    bounds: i
                        .bounds
                        .iter()
                        .map(|(t, i, m)| (lift(t), lift(i), *m))
                        .collect(),
                })
            })
            .collect();
        checked.sources = report.declarations.implementation_sources.clone();
        for (expr, symbol) in &report.source.resolution.expr_to_symbol {
            if let Some(span) = report.source.expression_ids.get_span(*expr) {
                let symbol = report.source.resolution.symbol_table.canonical(*symbol);
                checked.symbols.insert(span, symbol);
                if let Some(ty) = report.declarations.type_templates.get(&symbol) {
                    if ty.unknown_paths(|_| true).is_empty() {
                        checked.declarations.insert(
                            span,
                            ty.map_leaves(&mut |v| match *v {}, &mut |_| {
                                unreachable!("known declaration")
                            }),
                        );
                    }
                }
            }
        }
        for body in report.expressions.bodies.values() {
            for (expr, ty) in &body.expression_types {
                if let (Some(span), Some(ty)) =
                    (report.source.expression_ids.get_span(*expr), portable(ty))
                {
                    checked.expressions.insert(span, ty);
                }
            }
            for (expr, substitutions) in &body.instantiations {
                if let Some(span) = report.source.expression_ids.get_span(*expr) {
                    checked.instantiations.insert(
                        span,
                        substitutions
                            .iter()
                            .filter_map(|(p, t)| portable(t).map(|t| (*p, t)))
                            .collect(),
                    );
                }
            }
            for (expr, evidence) in &body.evidence {
                if let Some(span) = report.source.expression_ids.get_span(*expr) {
                    checked.evidence.insert(
                        span,
                        evidence
                            .iter()
                            .filter_map(|e| {
                                Some(Evidence {
                                    target: portable(&e.target)?,
                                    interface: portable(&e.interface)?,
                                    mode: e.mode,
                                    implementation: e.implementation,
                                })
                            })
                            .collect(),
                    );
                }
            }
        }
        for (expr, symbol) in &report.expressions.members {
            if let (Some(span), Some(function)) = (
                report.source.expression_ids.get_span(*expr),
                report
                    .source
                    .resolution
                    .symbol_table
                    .function_id(*symbol)
                    .and_then(|id| report.function(id)),
            ) {
                checked
                    .callable_parameters
                    .insert(span, function.signature.type_parameters.clone());
            }
        }
        for (name, registered) in self.engine.world.library().type_info.types() {
            if matches!(
                registered.definition().kind,
                compose_typeinfo::DefinitionKind::Interface
            ) {
                self.interface_specs.insert(registered.definition().identity.to_string(),registered.definition().methods.iter().filter(|method| method.receiver != compose_typeinfo::Receiver::Associated && !method.signature.bounds.iter().any(|(_,interface,mode)| *mode == EvidenceMode::Concrete && matches!(interface,T::App(identity,_) if identity == &registered.definition().identity))).map(|m| m.name.clone()).collect());
            }
            if let Some(binding) = self.engine.world.library().global.scope().get(name) {
                if let Value::Type(ty) = binding.read() {
                    checked
                        .type_values
                        .insert(registered.definition().identity.clone(), ty.clone());
                }
            }
        }
    }

    pub(crate) fn substitute_type(&self, ty: &T) -> T {
        compose_typeinfo::coherence::substitute(ty, &self.frames.top.type_parameters)
    }

    pub(crate) fn runtime_type(&self, ty: &T) -> Option<Type> {
        use compose_library::foundations::types::{Func, Str, UnitValue};
        let ty = self.substitute_type(ty);
        let base = match &ty {
            T::Int => Type::of::<i64>(),
            T::Bool => Type::of::<bool>(),
            T::Str => Type::of::<Str>(),
            T::Unit => Type::of::<UnitValue>(),
            T::Fn(..) => Type::of::<Func>(),
            T::App(name, _) => self.checked_interfaces.type_values.get(name)?.clone(),
            _ => return None,
        };
        Some(base.with_application(ty))
    }

    pub(crate) fn specialize(&self, value: Value, span: Span) -> Value {
        let Value::Func(mut func) = value else {
            return value;
        };
        if let Some(substitutions) = self.checked_interfaces.instantiations.get(&span) {
            func.type_arguments.extend(
                substitutions
                    .iter()
                    .map(|(id, ty)| (*id, self.substitute_type(ty))),
            );
        }
        if let (FuncKind::Closure(closure), Some(substitutions)) = (
            &mut func.kind,
            self.checked_interfaces.instantiations.get(&span),
        ) {
            closure.type_arguments.extend(
                substitutions
                    .iter()
                    .map(|(id, ty)| (*id, self.substitute_type(ty))),
            );
        }
        Value::Func(func)
    }

    pub(crate) fn dispatch_evidence(&self, span: Span) -> Option<Evidence> {
        let selected = self.interface_dispatch.get(&span)?;
        self.checked_interfaces
            .evidence
            .get(&span)?
            .iter()
            .rev()
            .find(|e| matches!(&e.interface, T::App(name,_) if name.to_string() == *selected))
            .cloned()
    }

    fn matches(template: &T, actual: &T, substitutions: &mut BTreeMap<TypeParameterId, T>) -> bool {
        match (template, actual) {
            (T::Param(id), _) => match substitutions.get(id) {
                Some(t) => t == actual,
                None => {
                    substitutions.insert(*id, actual.clone());
                    true
                }
            },
            (T::App(a, x), T::App(b, y)) => {
                a == b
                    && x.len() == y.len()
                    && x.iter()
                        .zip(y)
                        .all(|(t, a)| Self::matches(t, a, substitutions))
            }
            (T::Fn(x, a), T::Fn(y, b)) => {
                x.len() == y.len()
                    && x.iter().zip(y).all(|(t, a)| {
                        t.mode == a.mode && Self::matches(&t.ty, &a.ty, substitutions)
                    })
                    && Self::matches(a, b, substitutions)
            }
            _ => template == actual,
        }
    }

    fn selected_implementation(
        &self,
        target: &T,
        interface: &T,
        mode: EvidenceMode,
        active: &mut Vec<(T, T, EvidenceMode)>,
    ) -> Option<(usize, BTreeMap<TypeParameterId, T>)> {
        if mode == EvidenceMode::Dynamic && target == interface {
            return Some((usize::MAX, BTreeMap::new()));
        }
        let goal = (target.clone(), interface.clone(), mode);
        if active.len() >= 64 || active.contains(&goal) {
            return None;
        }
        active.push(goal);
        for (index, rule) in self.checked_interfaces.implementations.iter().enumerate() {
            let mut substitutions = BTreeMap::new();
            if !Self::matches(&rule.target, target, &mut substitutions)
                || !Self::matches(&rule.interface, interface, &mut substitutions)
            {
                continue;
            }
            if rule.bounds.iter().all(|(t, i, m)| {
                self.selected_implementation(
                    &compose_typeinfo::coherence::substitute(t, &substitutions),
                    &compose_typeinfo::coherence::substitute(i, &substitutions),
                    *m,
                    active,
                )
                .is_some()
            }) {
                active.pop();
                return Some((index, substitutions));
            }
        }
        active.pop();
        None
    }

    pub(crate) fn selected_member(
        &self,
        evidence: &Evidence,
        name: &str,
        span: Span,
    ) -> SourceResult<Value> {
        let target = self.substitute_type(&evidence.target);
        let interface = self.substitute_type(&evidence.interface);
        let selected = evidence
            .implementation
            .and_then(|index| {
                let rule = self.checked_interfaces.implementations.get(index)?;
                let mut substitutions = BTreeMap::new();
                (Self::matches(&rule.target, &target, &mut substitutions)
                    && Self::matches(&rule.interface, &interface, &mut substitutions))
                .then_some((index, substitutions))
            })
            .or_else(|| {
                self.selected_implementation(&target, &interface, evidence.mode, &mut Vec::new())
            });
        let Some((index, substitutions)) = selected else {
            bail!(
                span,
                "checked implementation evidence could not be instantiated for {target}: {interface}"
            );
        };
        if index == usize::MAX {
            return Ok(Value::Func(Func::from(FuncKind::Forwarding {
                interface,
                member: name.into(),
            })));
        }
        let T::App(identity, _) = &interface else {
            bail!(span, "invalid checked interface application");
        };
        let scope = self.checked_interfaces.scopes.get(&index);
        let override_binding = scope.and_then(|s| s.get(name));
        let binding = override_binding.or_else(|| {
            self.checked_interfaces
                .defaults
                .get(identity)
                .and_then(|s| s.get(name))
        });
        let Some(binding) = binding else {
            if *identity == compose_typeinfo::semantic::display_identity() && name == "display" {
                use compose_library::foundations::scope::NativeScope;
                return Ok(Value::scope()
                    .get("display")
                    .expect("native display adapter")
                    .read()
                    .clone());
            }
            bail!(
                span,
                "checked implementation is missing its runtime adapter for `{name}`"
            );
        };
        let mut value = binding.read().clone();
        if let Value::Func(func) = &mut value {
            func.type_arguments.extend(substitutions.clone());
        }
        if let Value::Func(Func {
            kind: FuncKind::Closure(closure),
            ..
        }) = &mut value
        {
            closure.type_arguments.extend(substitutions);
            if override_binding.is_none() {
                if let Some(self_parameter) = self.checked_interfaces.interface_self.get(identity) {
                    closure
                        .type_arguments
                        .insert(*self_parameter, target.clone());
                }
                if let (Some(parameters), T::App(_, args)) = (
                    self.checked_interfaces.interface_parameters.get(identity),
                    &interface,
                ) {
                    closure
                        .type_arguments
                        .extend(parameters.iter().zip(args).map(|(p, t)| (*p, t.clone())));
                }
            }
            // Contract instantiations supply Self and method-local binders for defaults.
            if let Some(arguments) = self.checked_interfaces.instantiations.get(&span) {
                closure.type_arguments.extend(
                    arguments
                        .iter()
                        .map(|(id, ty)| (*id, self.substitute_type(ty))),
                );
                if let (Some(parameters), Some(method)) = (
                    self.checked_interfaces.callable_parameters.get(&span),
                    closure.node.cast::<compose_syntax::ast::FnItem>(),
                ) {
                    use compose_syntax::ast::AstNode;
                    let interface_parameters =
                        self.checked_interfaces.interface_parameters.get(identity);
                    let self_parameter = self.checked_interfaces.interface_self.get(identity);
                    let locals: Vec<_> = parameters
                        .iter()
                        .filter(|id| {
                            Some(*id) != self_parameter
                                && interface_parameters.is_none_or(|p| !p.contains(id))
                        })
                        .filter_map(|id| arguments.get(id))
                        .collect();
                    for (parameter, argument) in method.type_args().items().zip(locals) {
                        if let Some(id) = self
                            .checked_interfaces
                            .symbols
                            .get(&parameter.ident().span())
                        {
                            closure.type_arguments.insert(
                                TypeParameterId::from_symbol(*id),
                                self.substitute_type(argument),
                            );
                        }
                    }
                }
            }
        }
        Ok(value)
    }

    pub(crate) fn coerce_checked(
        &self,
        value: Value,
        evidence: &Evidence,
        span: Span,
    ) -> SourceResult<Value> {
        let interface = self.substitute_type(&evidence.interface);
        if let Value::Interface(existing) = &value {
            if existing.ty.application() == Some(&interface) {
                return Ok(value);
            }
        }
        let T::App(identity, _) = &interface else {
            bail!(span, "invalid interface application");
        };
        let methods = self
            .interface_specs
            .get(&identity.to_string())
            .cloned()
            .unwrap_or_default();
        let mut scope = Scope::new_lexical();
        for name in methods {
            let member = self.selected_member(evidence, &name, span)?;
            scope.bind(name.into(), Binding::new(member, span));
        }
        let ty = Type::class_with_scope(identity.to_string().into(), vec![], scope)
            .with_application(interface);
        Ok(Value::Interface(Box::new(
            compose_library::foundations::value::InterfaceValue { value, ty },
        )))
    }
}
