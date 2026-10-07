//! Explicit native interface declarations and complete, atomic callable witnesses.
//!
//! Register a native implementation through the corresponding [`Library`] method.
//! Registration validates every required member before publishing runtime scope
//! and static metadata, so a failed implementation leaves the library unchanged.
use crate::diag::bail;
use crate::foundations::args::Args;
use crate::foundations::scope::{Binding, Scope};
use crate::foundations::types::func::{FuncKind, FuncType, NativeFuncData};
use crate::foundations::types::{Func, Type};
use crate::{Library, Value};
use compose_typeinfo::semantic::DeclaredType as T;
use compose_typeinfo::{
    CallableSignature, DeclarationError, DeclarationErrorKind, DefinitionKind, EvidenceMode,
    FunctionParameter, GenericParameter, InterfaceImplementation, MethodDefinition, Receiver,
    TypeDefinition, TypeName, TypeParameterId,
};
use std::collections::{BTreeMap, HashSet};
use std::sync::LazyLock;

fn invalid(interface: &T, message: impl Into<String>) -> Vec<DeclarationError> {
    vec![DeclarationError {
        export: interface.to_string(),
        path: vec![],
        kind: DeclarationErrorKind::InvalidCallable(message.into()),
    }]
}

impl Library {
    /// Opt in to Rust's `From<S>` using an explicit cloned-input policy. Source
    /// aliases remain valid; this API cannot extract unique ownership of a heap payload.
    pub fn register_from_cloned<S, D>(&mut self, owner: &str) -> Result<(), Vec<DeclarationError>>
    where
        S: crate::foundations::types::NativeType
            + crate::foundations::cast::FromValue
            + Clone
            + 'static,
        D: crate::foundations::types::NativeType
            + crate::foundations::cast::IntoValue
            + From<S>
            + 'static,
    {
        fn adapter<S, D>(_vm: &mut dyn crate::Vm, args: &mut Args) -> crate::SourceResult<Value>
        where
            S: crate::foundations::cast::FromValue + Clone,
            D: crate::foundations::cast::IntoValue + From<S>,
        {
            let input: S = args.expect("value")?;
            args.clone().finish()?;
            Ok(D::from(input.clone()).into_value())
        }
        fn signature<
            S: crate::foundations::types::NativeType,
            D: crate::foundations::types::NativeType,
        >() -> Option<CallableSignature> {
            Some(CallableSignature::new(
                vec![],
                vec![FunctionParameter::positional(S::type_expression(
                    &S::definition(),
                ))],
                D::type_expression(&D::definition()),
            ))
        }
        let source = S::type_expression(&S::definition());
        let target = D::type_expression(&D::definition());
        if S::parameter_count() != 0 || D::parameter_count() != 0 {
            return Err(invalid(
                &T::App(CONVERSIONS.from.clone(), vec![source]),
                "generic native conversions require an explicitly applied adapter signature",
            ));
        }
        // NativeFuncData uses static adapters; metadata is immutable and retained
        // with the library's registered callable for its lifetime.
        let data = Box::leak(Box::new(NativeFuncData {
            name: "from",
            fn_type: FuncType::Associated,
            scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
            signature: LazyLock::new(signature::<S, D>),
            closure: adapter::<S, D>,
        }));
        let mut scope = Scope::new_lexical();
        scope.bind(
            "from".into(),
            Binding::new(Func::from(&*data), compose_syntax::Span::detached()),
        );
        self.register_native_implementation(
            owner,
            InterfaceImplementation {
                target,
                interface: T::App(CONVERSIONS.from.clone(), vec![source]),
                bounds: vec![],
            },
            scope,
        )
    }
    /// Register a Compose declaration marker without constructing a Rust trait object.
    pub fn define_native_interface<I: crate::foundations::type_info::NativeInterface>(
        &mut self,
    ) -> Result<(), Vec<DeclarationError>> {
        let definition = I::definition();
        let application = T::App(
            definition.identity.clone(),
            definition
                .parameters
                .iter()
                .copied()
                .map(T::Param)
                .collect(),
        );
        self.type_info
            .register_type(I::NAME, definition, application.clone())?;
        self.type_owners.insert(
            I::identity(),
            I::OWNER.split("::").next().unwrap_or(I::OWNER).into(),
        );
        self.global.scope_mut().define(
            I::NAME,
            Type::class(I::NAME.into(), vec![]).with_application(application),
        );
        Ok(())
    }

    /// A witness is published only after ownership, graph coherence, every required
    /// member, and all callable schemes have been validated together.
    pub fn register_native_implementation(
        &mut self,
        owner: &str,
        implementation: InterfaceImplementation,
        adapters: Scope,
    ) -> Result<(), Vec<DeclarationError>> {
        let T::App(identity, arguments) = &implementation.interface else {
            return Err(invalid(
                &implementation.interface,
                "implementation must name an applied interface",
            ));
        };
        let Some(registered) = self
            .type_info
            .types()
            .find_map(|(_, t)| (t.definition().identity == *identity).then_some(t))
        else {
            return Err(invalid(&implementation.interface, "unknown interface"));
        };
        if !matches!(registered.definition().kind, DefinitionKind::Interface) {
            return Err(invalid(
                &implementation.interface,
                "implementation must name an interface",
            ));
        }
        let owner = owner.split("::").next().unwrap_or(owner);
        let owns = |ty: &T| {
            matches!(ty,T::App(name,_) if self.type_owners.get(name).is_some_and(|o| o == owner))
                || (owner == "compose_core" && matches!(ty, T::Int | T::Bool | T::Str | T::Unit))
        };
        let mut slots = vec![&implementation.target];
        slots.extend(arguments);
        let local = slots.iter().position(|ty| owns(ty));
        if self.type_owners.get(identity).is_none_or(|o| o != owner)
            && local.is_none_or(|index| slots[..index].iter().any(|t| matches!(t, T::Param(_))))
        {
            return Err(invalid(
                &implementation.interface,
                "orphan implementation: no ordered outer local nominal type covers this implementation",
            ));
        }
        if arguments.len() != registered.definition().parameters.len() {
            return Err(invalid(
                &implementation.interface,
                "wrong number of interface arguments",
            ));
        }
        let mut substitutions: BTreeMap<_, _> = registered
            .definition()
            .parameters
            .iter()
            .zip(arguments)
            .map(|(p, t)| (*p, t.clone()))
            .collect();
        let mut impl_binders = HashSet::new();
        compose_typeinfo::coherence::parameters(&implementation.target, &mut |p| {
            impl_binders.insert(p);
        });
        compose_typeinfo::coherence::parameters(&implementation.interface, &mut |p| {
            impl_binders.insert(p);
        });
        for method in &registered.definition().methods {
            let Some(binding) = adapters.get(&method.name) else {
                return Err(invalid(
                    &implementation.interface,
                    format!("missing native adapter `{}`", method.name),
                ));
            };
            let Value::Func(func) = binding.read() else {
                return Err(invalid(
                    &implementation.interface,
                    "native adapter must be callable",
                ));
            };
            let FuncKind::Native(data) = &func.kind else {
                return Err(invalid(
                    &implementation.interface,
                    "native witness requires checked native adapters",
                ));
            };
            let Some(actual) = data.signature() else {
                return Err(invalid(
                    &implementation.interface,
                    "runtime-only adapters cannot establish a statically checked interface implementation",
                ));
            };
            let mut own_bound = None;
            for (index, (target, interface, _)) in method.signature.bounds.iter().enumerate() {
                if let (T::Param(parameter), T::App(name, _)) = (target, interface) {
                    if name == identity {
                        substitutions.insert(*parameter, implementation.target.clone());
                        own_bound = Some(index);
                    }
                }
            }
            // Method-local binders are alpha-equivalent. Impl parameters are already
            // constrained by the two implementation slots.
            let locals: Vec<_> = method
                .signature
                .type_parameters
                .iter()
                .filter(|p| !substitutions.contains_key(&p.id))
                .collect();
            let actual_locals: Vec<_> = actual
                .type_parameters
                .iter()
                .filter(|p| !impl_binders.contains(&p.id))
                .collect();
            if locals.len() != actual_locals.len() {
                return Err(invalid(
                    &implementation.interface,
                    "native adapter generic binder scheme does not match its contract",
                ));
            }
            for (p, q) in locals.iter().zip(actual_locals) {
                substitutions.insert(p.id, T::Param(q.id));
            }
            let substitute = |t: &T| compose_typeinfo::coherence::substitute(t, &substitutions);
            let expected = T::Fn(
                method
                    .signature
                    .parameters
                    .iter()
                    .map(|p| p.map_type(substitute(&p.ty)))
                    .collect(),
                Box::new(substitute(&method.signature.result)),
            );
            let actual_type = T::Fn(actual.parameters.clone(), Box::new(actual.result.clone()));
            let receiver = match data.fn_type {
                FuncType::Associated => Receiver::Associated,
                FuncType::Method => Receiver::Shared,
                FuncType::MethodMut => Receiver::Mutable,
            };
            if expected != actual_type || receiver != method.receiver {
                return Err(invalid(
                    &implementation.interface,
                    format!(
                        "native adapter `{}` does not match its interface signature",
                        method.name
                    ),
                ));
            }
            let mut expected_bounds: Vec<_> = method
                .signature
                .bounds
                .iter()
                .enumerate()
                .filter(|(i, _)| Some(*i) != own_bound)
                .map(|(_, (t, i, m))| (substitute(t), substitute(i), *m))
                .collect();
            expected_bounds.extend(implementation.bounds.clone());
            if expected_bounds.len() != actual.bounds.len()
                || expected_bounds.iter().any(|b| !actual.bounds.contains(b))
            {
                return Err(invalid(
                    &implementation.interface,
                    "native adapter requirement scheme does not match its contract and implementation bounds",
                ));
            }
        }
        if adapters.bindings().iter().any(|(name, _)| {
            !registered
                .definition()
                .methods
                .iter()
                .any(|m| m.name == name.as_str())
        }) {
            return Err(invalid(
                &implementation.interface,
                "native witness contains a member not declared by its interface",
            ));
        }
        let index = self.type_info.implementations().len();
        let mut builder = self.type_info.to_builder();
        builder.add_implementation(implementation);
        let registry = builder.finish()?;
        self.type_info = registry;
        self.implementation_scopes.insert(index, adapters);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::foundations::type_info::NativeInterface;

    #[compose_macros::interface]
    #[allow(
        dead_code,
        reason = "the trait is compile-time input to the interface macro and is not called by the test"
    )]
    trait Factory<T> {
        fn make(value: T) -> Self;
    }

    #[test]
    fn markers_support_rust_traits_that_cannot_form_trait_objects() {
        assert_eq!(FactoryInterface::parameter_count(), 1);
        assert_eq!(FactoryInterface::identity(), FactoryInterface::identity());
        let mut library = Library::empty();
        library
            .define_native_interface::<FactoryInterface>()
            .unwrap();
        assert_eq!(
            library
                .type_info
                .type_by_name("Factory")
                .unwrap()
                .definition()
                .parameters
                .len(),
            1
        );
    }

    #[test]
    fn incomplete_native_implementations_do_not_publish_any_state() {
        let mut library = Library::default();
        let before = library.type_info.implementations().len();
        let descriptor = InterfaceImplementation {
            target: T::Str,
            interface: T::App(CONVERSIONS.from.clone(), vec![T::Int]),
            bounds: vec![],
        };
        let errors = library
            .register_native_implementation("compose_library", descriptor, Scope::new_lexical())
            .unwrap_err();
        assert!(
            matches!(&errors[0].kind,DeclarationErrorKind::InvalidCallable(message) if message.contains("missing native adapter"))
        );
        assert_eq!(library.type_info.implementations().len(), before);
        assert_eq!(library.implementation_scopes.len(), 6);
    }

    #[test]
    fn reused_native_binder_identity_reports_overlap_without_recursive_substitution() {
        let mut library = Library::default();
        let parameter = CONVERSIONS.argument;
        let data = Box::leak(Box::new(NativeFuncData {
            name: "from",
            fn_type: FuncType::Associated,
            scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
            signature: LazyLock::new(|| {
                Some(CallableSignature::new(
                    vec![GenericParameter {
                        id: CONVERSIONS.argument,
                        name: "T".into(),
                    }],
                    vec![FunctionParameter::positional(T::Param(
                        CONVERSIONS.argument,
                    ))],
                    T::Param(CONVERSIONS.argument),
                ))
            }),
            closure: |_, args| {
                let value: Value = args.expect("value")?;
                args.clone().finish()?;
                Ok(value)
            },
        }));
        let mut scope = Scope::new_lexical();
        scope.bind(
            "from".into(),
            Binding::new(Func::from(&*data), compose_syntax::Span::detached()),
        );
        let before = library.type_info.implementations().len();
        let errors = library
            .register_native_implementation(
                "compose_library",
                InterfaceImplementation {
                    target: T::Param(parameter),
                    interface: T::App(CONVERSIONS.from.clone(), vec![T::Param(parameter)]),
                    bounds: vec![],
                },
                scope,
            )
            .unwrap_err();
        assert!(
            errors
                .iter()
                .any(|error| error.kind == DeclarationErrorKind::OverlappingImplementation),
            "{errors:?}"
        );
        assert_eq!(library.type_info.implementations().len(), before);
    }
}

struct ConversionDeclarations {
    from: TypeName,
    into: TypeName,
    source: TypeParameterId,
    target: TypeParameterId,
    from_self: TypeParameterId,
    into_self: TypeParameterId,
    argument: TypeParameterId,
}
static CONVERSIONS: LazyLock<ConversionDeclarations> = LazyLock::new(|| ConversionDeclarations {
    from: TypeName::new("From"),
    into: TypeName::new("Into"),
    source: TypeParameterId::fresh(),
    target: TypeParameterId::fresh(),
    from_self: TypeParameterId::fresh(),
    into_self: TypeParameterId::fresh(),
    argument: TypeParameterId::fresh(),
});
fn binder(id: TypeParameterId, name: &str) -> GenericParameter {
    GenericParameter {
        id,
        name: name.into(),
    }
}

pub(crate) fn add_conversion_declarations(builder: &mut compose_typeinfo::TypeInfoBuilder) {
    for (name, identity, self_parameter, receiver, member, mode) in [
        (
            "From",
            CONVERSIONS.from.clone(),
            CONVERSIONS.from_self,
            Receiver::Associated,
            "from",
            EvidenceMode::Concrete,
        ),
        (
            "Into",
            CONVERSIONS.into.clone(),
            CONVERSIONS.into_self,
            Receiver::Shared,
            "into",
            EvidenceMode::Dynamic,
        ),
    ] {
        let t = T::Param(CONVERSIONS.argument);
        let s = T::Param(self_parameter);
        let application = T::App(identity.clone(), vec![t.clone()]);
        let (parameters, result) = if receiver == Receiver::Associated {
            (vec![FunctionParameter::positional(t)], s.clone())
        } else {
            (vec![FunctionParameter::positional(s.clone())], t)
        };
        let signature = CallableSignature {
            type_parameters: vec![
                binder(CONVERSIONS.argument, "T"),
                binder(self_parameter, "Self"),
            ],
            parameters,
            result,
            bounds: vec![(s, application.clone(), mode)],
        };
        builder.add_type(
            name,
            TypeDefinition {
                identity,
                parameters: vec![CONVERSIONS.argument],
                kind: DefinitionKind::Interface,
                methods: vec![MethodDefinition {
                    name: member.into(),
                    signature,
                    receiver,
                }],
            },
            application,
        );
    }
}

static IDENTITY: LazyLock<NativeFuncData> = LazyLock::new(|| NativeFuncData {
    name: "from",
    scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
    fn_type: FuncType::Associated,
    signature: LazyLock::new(|| {
        Some(CallableSignature::new(
            vec![binder(CONVERSIONS.source, "T")],
            vec![FunctionParameter::positional(T::Param(CONVERSIONS.source))],
            T::Param(CONVERSIONS.source),
        ))
    }),
    closure: |_, args| {
        let value: Value = args.expect("value")?;
        args.clone().finish()?;
        Ok(value)
    },
});

static BLANKET_INTO: LazyLock<NativeFuncData> = LazyLock::new(|| NativeFuncData {
    name: "into",
    scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
    fn_type: FuncType::Method,
    signature: LazyLock::new(|| {
        Some(CallableSignature {
            type_parameters: vec![
                binder(CONVERSIONS.source, "T"),
                binder(CONVERSIONS.target, "U"),
            ],
            parameters: vec![FunctionParameter::positional(T::Param(CONVERSIONS.source))],
            result: T::Param(CONVERSIONS.target),
            bounds: vec![(
                T::Param(CONVERSIONS.target),
                T::App(CONVERSIONS.from.clone(), vec![T::Param(CONVERSIONS.source)]),
                EvidenceMode::Concrete,
            )],
        })
    }),
    closure: |vm, args| {
        let value: Value = args.expect("self")?;
        args.clone().finish()?;
        let Some(source) = vm.type_argument(CONVERSIONS.source) else {
            bail!(args.span, "missing checked source type for conversion");
        };
        let Some(target) = vm.type_argument(CONVERSIONS.target) else {
            bail!(args.span, "missing checked target type for conversion");
        };
        vm.call_interface(
            &target,
            &T::App(CONVERSIONS.from.clone(), vec![source]),
            EvidenceMode::Concrete,
            "from",
            Args::new(args.span, [value]),
        )
    },
});

pub(crate) fn install_conversions(library: &mut Library) {
    for (name, identity) in [
        ("From", CONVERSIONS.from.clone()),
        ("Into", CONVERSIONS.into.clone()),
    ] {
        library.global.scope_mut().define(
            name,
            Type::class(name.into(), vec![])
                .with_application(T::App(identity, vec![T::Param(CONVERSIONS.argument)])),
        );
    }
    let mut identity = Scope::new_lexical();
    identity.bind(
        "from".into(),
        Binding::new(Func::from(&*IDENTITY), compose_syntax::Span::detached()),
    );
    library
        .register_native_implementation(
            "compose_library",
            InterfaceImplementation {
                target: T::Param(CONVERSIONS.source),
                interface: T::App(CONVERSIONS.from.clone(), vec![T::Param(CONVERSIONS.source)]),
                bounds: vec![],
            },
            identity,
        )
        .expect("checked identity conversion");
    let mut into = Scope::new_lexical();
    into.bind(
        "into".into(),
        Binding::new(Func::from(&*BLANKET_INTO), compose_syntax::Span::detached()),
    );
    library
        .register_native_implementation(
            "compose_library",
            InterfaceImplementation {
                target: T::Param(CONVERSIONS.source),
                interface: T::App(CONVERSIONS.into.clone(), vec![T::Param(CONVERSIONS.target)]),
                bounds: BLANKET_INTO
                    .signature()
                    .expect("checked signature")
                    .bounds
                    .clone(),
            },
            into,
        )
        .expect("checked blanket conversion");
}

fn primitive_equality(_vm: &mut dyn crate::Vm, args: &mut Args) -> crate::SourceResult<Value> {
    let left: Value = args.expect("self")?;
    let right: Value = args.expect("other")?;
    args.clone().finish()?;
    let equal = match (left, right) {
        (Value::Int(a), Value::Int(b)) => a == b,
        (Value::Bool(a), Value::Bool(b)) => a == b,
        (Value::Str(a), Value::Str(b)) => a == b,
        (Value::Unit(_), Value::Unit(_)) => true,
        _ => bail!(
            args.span,
            "primitive equality adapter received values outside its checked signature"
        ),
    };
    Ok(Value::Bool(equal))
}

fn equality_signature<N: crate::foundations::types::NativeType>() -> Option<CallableSignature> {
    let ty = N::type_expression(&N::definition());
    Some(CallableSignature::new(
        vec![],
        vec![
            FunctionParameter::positional(ty.clone()),
            FunctionParameter::positional(ty),
        ],
        T::Bool,
    ))
}

pub(crate) fn install_equality(library: &mut Library) {
    let identity = compose_typeinfo::semantic::partial_eq_identity();
    library
        .type_owners
        .insert(identity.clone(), "compose_core".into());
    library
        .global
        .scope_mut()
        .define("PartialEq", Type::class("PartialEq".into(), vec![]));
    for (ty, signature) in [
        (
            T::Int,
            equality_signature::<i64> as fn() -> Option<CallableSignature>,
        ),
        (
            T::Bool,
            equality_signature::<bool> as fn() -> Option<CallableSignature>,
        ),
        (
            T::Str,
            equality_signature::<crate::foundations::types::Str>
                as fn() -> Option<CallableSignature>,
        ),
        (
            T::Unit,
            equality_signature::<crate::foundations::types::UnitValue>
                as fn() -> Option<CallableSignature>,
        ),
    ] {
        let data = Box::leak(Box::new(NativeFuncData {
            name: "eq",
            fn_type: FuncType::Method,
            scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
            signature: LazyLock::new(signature),
            closure: primitive_equality,
        }));
        let mut scope = Scope::new_lexical();
        scope.bind(
            "eq".into(),
            Binding::new(Func::from(&*data), compose_syntax::Span::detached()),
        );
        library
            .register_native_implementation(
                "compose_core",
                InterfaceImplementation {
                    target: ty.clone(),
                    interface: T::App(identity.clone(), vec![ty]),
                    bounds: vec![],
                },
                scope,
            )
            .expect("checked primitive equality");
    }
}
