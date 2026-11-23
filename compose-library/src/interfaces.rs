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

type DeclarationResult<T> = Result<T, Vec<DeclarationError>>;

compose_utils::define_dense_id! {
    /// Position of a requirement in a method's declared bound list.
    struct MethodBoundIndex;
}

fn invalid(interface: &T, message: impl Into<String>) -> Vec<DeclarationError> {
    vec![DeclarationError {
        export: interface.to_string(),
        path: vec![],
        kind: DeclarationErrorKind::InvalidCallable(message.into()),
    }]
}

fn crate_name(path: &str) -> &str {
    path.split_once("::").map_or(path, |(name, _)| name)
}

/// Native function entry point, as stored in [`NativeFuncData::closure`].
type NativeClosure = fn(&mut dyn crate::Vm, &mut Args) -> crate::SourceResult<Value>;

/// Returns the process-wide native function for this adapter, creating it once.
///
/// Native functions are referenced as `&'static` data, so a function registered
/// while building a [`Library`] must outlive it. Interning by name, receiver
/// access, and entry points bounds that memory by the adapters the program
/// contains rather than by how many libraries a host builds. Identical entry
/// points describe identical behavior, so sharing one allocation is sound even
/// when the compiler folds equal functions together.
fn retain_native_function(
    name: &'static str,
    fn_type: FuncType,
    signature: fn() -> Option<CallableSignature>,
    closure: NativeClosure,
) -> &'static NativeFuncData {
    type Key = (&'static str, u8, usize, usize);
    static RETAINED: LazyLock<
        std::sync::Mutex<std::collections::HashMap<Key, &'static NativeFuncData>>,
    > = LazyLock::new(Default::default);
    let access = match fn_type {
        FuncType::Method => 0,
        FuncType::MethodMut => 1,
        FuncType::Associated => 2,
    };
    let key = (name, access, signature as usize, closure as usize);
    let mut retained = RETAINED
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    retained.entry(key).or_insert_with(|| {
        Box::leak(Box::new(NativeFuncData {
            name,
            fn_type,
            scope: LazyLock::new(|| Box::leak(Box::new(Scope::new_lexical()))),
            signature: LazyLock::new(signature),
            closure,
        }))
    })
}

fn adapter_scope(data: &'static NativeFuncData) -> Scope {
    let mut scope = Scope::new_lexical();
    scope.bind(
        data.name.into(),
        Binding::new(Func::from(data), compose_syntax::Span::detached()),
    );
    scope
}

fn validate_native_implementation(
    library: &Library,
    owner: &str,
    implementation: &InterfaceImplementation,
    adapters: &Scope,
) -> DeclarationResult<()> {
    let T::App(identity, arguments) = &implementation.interface else {
        return Err(invalid(
            &implementation.interface,
            "implementation must name an applied interface",
        ));
    };
    let definition = interface_definition(library, &implementation.interface, identity)?;
    validate_implementation_owner(
        library,
        crate_name(owner),
        implementation,
        identity,
        arguments,
    )?;
    if arguments.len() != definition.parameters.len() {
        return Err(invalid(
            &implementation.interface,
            "wrong number of interface arguments",
        ));
    }

    let substitutions: BTreeMap<_, _> = definition
        .parameters
        .iter()
        .zip(arguments)
        .map(|(parameter, argument)| (*parameter, argument.clone()))
        .collect();
    let binders = implementation_binders(implementation);
    for method in &definition.methods {
        validate_native_adapter(
            method,
            identity,
            implementation,
            adapters,
            &substitutions,
            &binders,
        )?;
    }
    validate_adapter_names(definition, &implementation.interface, adapters)
}

fn interface_definition<'a>(
    library: &'a Library,
    application: &T,
    identity: &TypeName,
) -> DeclarationResult<&'a TypeDefinition> {
    let Some(registered) = library.type_info.types().find_map(|(_, registered)| {
        (registered.definition().identity == *identity).then_some(registered)
    }) else {
        return Err(invalid(application, "unknown interface"));
    };
    if !matches!(registered.definition().kind, DefinitionKind::Interface) {
        return Err(invalid(
            application,
            "implementation must name an interface",
        ));
    }
    Ok(registered.definition())
}

fn validate_implementation_owner(
    library: &Library,
    owner: &str,
    implementation: &InterfaceImplementation,
    identity: &TypeName,
    arguments: &[T],
) -> DeclarationResult<()> {
    let owns = |ty: &T| {
        matches!(ty, T::App(name, _) if library.type_owners.get(name).is_some_and(|registered| registered == owner))
            || (owner == "compose_core" && matches!(ty, T::Int | T::Bool | T::Str | T::Unit))
    };
    let slots = std::iter::once(&implementation.target)
        .chain(arguments)
        .collect::<Vec<_>>();
    let local = slots.iter().position(|ty| owns(ty));
    let owns_interface = library
        .type_owners
        .get(identity)
        .is_some_and(|registered| registered == owner);
    let uncovered_parameter =
        local.is_none_or(|index| slots[..index].iter().any(|ty| matches!(ty, T::Param(_))));
    if !owns_interface && uncovered_parameter {
        return Err(invalid(
            &implementation.interface,
            "orphan implementation: no ordered outer local nominal type covers this implementation",
        ));
    }
    Ok(())
}

fn implementation_binders(implementation: &InterfaceImplementation) -> HashSet<TypeParameterId> {
    let mut binders = HashSet::new();
    compose_typeinfo::coherence::parameters(&implementation.target, &mut |parameter| {
        binders.insert(parameter);
    });
    compose_typeinfo::coherence::parameters(&implementation.interface, &mut |parameter| {
        binders.insert(parameter);
    });
    binders
}

fn validate_native_adapter(
    method: &MethodDefinition,
    identity: &TypeName,
    implementation: &InterfaceImplementation,
    adapters: &Scope,
    interface_substitutions: &BTreeMap<TypeParameterId, T>,
    implementation_binders: &HashSet<TypeParameterId>,
) -> DeclarationResult<()> {
    let Some(binding) = adapters.get(&method.name) else {
        return Err(invalid(
            &implementation.interface,
            format!("missing native adapter `{}`", method.name),
        ));
    };
    let Value::Func(function) = binding.read() else {
        return Err(invalid(
            &implementation.interface,
            "native adapter must be callable",
        ));
    };
    let FuncKind::Native(data) = &function.kind else {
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

    let mut substitutions = interface_substitutions.clone();
    let own_bound =
        bind_implementation_target(method, identity, &implementation.target, &mut substitutions);
    align_method_binders(
        method,
        actual,
        implementation_binders,
        &mut substitutions,
        &implementation.interface,
    )?;
    validate_adapter_signature(
        method,
        data.fn_type,
        actual,
        implementation,
        &substitutions,
        own_bound,
    )
}

fn bind_implementation_target(
    method: &MethodDefinition,
    identity: &TypeName,
    target: &T,
    substitutions: &mut BTreeMap<TypeParameterId, T>,
) -> Option<MethodBoundIndex> {
    method
        .signature
        .bounds
        .iter()
        .enumerate()
        .find_map(|(index, (bound_target, interface, _))| {
            let (T::Param(parameter), T::App(name, _)) = (bound_target, interface) else {
                return None;
            };
            (name == identity).then(|| {
                substitutions.insert(*parameter, target.clone());
                MethodBoundIndex::from_index(index)
            })
        })
}

fn align_method_binders(
    method: &MethodDefinition,
    actual: &CallableSignature,
    implementation_binders: &HashSet<TypeParameterId>,
    substitutions: &mut BTreeMap<TypeParameterId, T>,
    interface: &T,
) -> DeclarationResult<()> {
    let expected = method
        .signature
        .type_parameters
        .iter()
        .filter(|parameter| !substitutions.contains_key(&parameter.id))
        .collect::<Vec<_>>();
    let actual = actual
        .type_parameters
        .iter()
        .filter(|parameter| !implementation_binders.contains(&parameter.id))
        .collect::<Vec<_>>();
    if expected.len() != actual.len() {
        return Err(invalid(
            interface,
            "native adapter generic binder scheme does not match its contract",
        ));
    }
    for (expected, actual) in expected.into_iter().zip(actual) {
        substitutions.insert(expected.id, T::Param(actual.id));
    }
    Ok(())
}

fn validate_adapter_signature(
    method: &MethodDefinition,
    fn_type: FuncType,
    actual: &CallableSignature,
    implementation: &InterfaceImplementation,
    substitutions: &BTreeMap<TypeParameterId, T>,
    own_bound: Option<MethodBoundIndex>,
) -> DeclarationResult<()> {
    let substitute = |ty: &T| compose_typeinfo::coherence::substitute(ty, substitutions);
    let expected_type = T::Fn(
        method
            .signature
            .parameters
            .iter()
            .map(|parameter| parameter.map_type(substitute(&parameter.ty)))
            .collect(),
        Box::new(substitute(&method.signature.result)),
    );
    let actual_type = T::Fn(actual.parameters.clone(), Box::new(actual.result.clone()));
    if expected_type != actual_type || native_receiver(fn_type) != method.receiver {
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
        .filter(|(index, _)| Some(MethodBoundIndex::from_index(*index)) != own_bound)
        .map(|(_, (target, interface, mode))| (substitute(target), substitute(interface), *mode))
        .collect();
    expected_bounds.extend(implementation.bounds.clone());
    if expected_bounds.len() != actual.bounds.len()
        || expected_bounds
            .iter()
            .any(|bound| !actual.bounds.contains(bound))
    {
        return Err(invalid(
            &implementation.interface,
            "native adapter requirement scheme does not match its contract and implementation bounds",
        ));
    }
    Ok(())
}

fn native_receiver(fn_type: FuncType) -> Receiver {
    match fn_type {
        FuncType::Associated => Receiver::Associated,
        FuncType::Method => Receiver::Shared,
        FuncType::MethodMut => Receiver::Mutable,
    }
}

fn validate_adapter_names(
    definition: &TypeDefinition,
    interface: &T,
    adapters: &Scope,
) -> DeclarationResult<()> {
    let has_extra_member = adapters.bindings().keys().any(|name| {
        !definition
            .methods
            .iter()
            .any(|method| method.name == name.as_str())
    });
    if has_extra_member {
        return Err(invalid(
            interface,
            "native witness contains a member not declared by its interface",
        ));
    }
    Ok(())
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
            args.finish()?;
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
        let data = retain_native_function(
            "from",
            FuncType::Associated,
            signature::<S, D>,
            adapter::<S, D>,
        );
        self.register_native_implementation(
            owner,
            InterfaceImplementation {
                target,
                interface: T::App(CONVERSIONS.from.clone(), vec![source]),
                bounds: vec![],
            },
            adapter_scope(data),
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
        self.type_owners
            .insert(I::identity(), crate_name(I::OWNER).into());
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
        validate_native_implementation(self, owner, &implementation, &adapters)?;
        let id = self.type_info.register_implementation(implementation)?;
        self.implementation_scopes.insert(id, adapters);
        Ok(())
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
            bindings: vec![],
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
        args.finish()?;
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
            bindings: vec![],
        })
    }),
    closure: |vm, args| {
        let value: Value = args.expect("self")?;
        args.finish()?;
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
    library
        .register_native_implementation(
            "compose_library",
            InterfaceImplementation {
                target: T::Param(CONVERSIONS.source),
                interface: T::App(CONVERSIONS.from.clone(), vec![T::Param(CONVERSIONS.source)]),
                bounds: vec![],
            },
            adapter_scope(&IDENTITY),
        )
        .expect("checked identity conversion");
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
            adapter_scope(&BLANKET_INTO),
        )
        .expect("checked blanket conversion");
}

fn primitive_equality(_vm: &mut dyn crate::Vm, args: &mut Args) -> crate::SourceResult<Value> {
    let left: Value = args.expect("self")?;
    let right: Value = args.expect("other")?;
    args.finish()?;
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
        let data = retain_native_function("eq", FuncType::Method, signature, primitive_equality);
        library
            .register_native_implementation(
                "compose_core",
                InterfaceImplementation {
                    target: ty.clone(),
                    interface: T::App(identity.clone(), vec![ty]),
                    bounds: vec![],
                },
                adapter_scope(data),
            )
            .expect("checked primitive equality");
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
        let mut library = Library::empty();
        library
            .define_native_interface::<FactoryInterface>()
            .expect("valid factory interface");
        assert_eq!(
            library
                .type_info
                .type_by_name("Factory")
                .expect("registered factory interface")
                .definition()
                .parameters
                .len(),
            1
        );
    }

    #[test]
    fn incomplete_native_implementations_do_not_publish_any_state() {
        let mut library = Library::default();
        let implementation_count = library.type_info.implementations().len();
        let scope_count = library.implementation_scopes.len();
        let descriptor = InterfaceImplementation {
            target: T::Str,
            interface: T::App(CONVERSIONS.from.clone(), vec![T::Int]),
            bounds: vec![],
        };
        let errors = library
            .register_native_implementation("compose_library", descriptor, Scope::new_lexical())
            .expect_err("incomplete implementation must fail");
        assert!(errors.iter().any(
            |error| matches!(&error.kind,DeclarationErrorKind::InvalidCallable(message) if message.contains("missing native adapter"))
        ));
        assert_eq!(
            library.type_info.implementations().len(),
            implementation_count
        );
        assert_eq!(library.implementation_scopes.len(), scope_count);
    }

    #[test]
    fn registering_the_same_native_adapter_again_reuses_its_function() {
        fn signature() -> Option<CallableSignature> {
            None
        }
        fn closure(_: &mut dyn crate::Vm, args: &mut Args) -> crate::SourceResult<Value> {
            args.finish()?;
            Ok(Value::Unit(crate::foundations::types::UnitValue))
        }
        let first = retain_native_function("probe", FuncType::Associated, signature, closure);
        let again = retain_native_function("probe", FuncType::Associated, signature, closure);
        assert!(std::ptr::eq(first, again));
        let other = retain_native_function("probe", FuncType::Method, signature, closure);
        assert!(!std::ptr::eq(first, other));
    }

    #[test]
    fn reused_native_binder_identity_reports_overlap_without_recursive_substitution() {
        let mut library = Library::default();
        let parameter = CONVERSIONS.argument;
        let data = retain_native_function(
            "from",
            FuncType::Associated,
            || {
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
            },
            |_, args| {
                let value: Value = args.expect("value")?;
                args.finish()?;
                Ok(value)
            },
        );
        let implementation_count = library.type_info.implementations().len();
        let errors = library
            .register_native_implementation(
                "compose_library",
                InterfaceImplementation {
                    target: T::Param(parameter),
                    interface: T::App(CONVERSIONS.from.clone(), vec![T::Param(parameter)]),
                    bounds: vec![],
                },
                adapter_scope(data),
            )
            .expect_err("overlapping implementation must fail");
        assert!(
            errors
                .iter()
                .any(|error| error.kind == DeclarationErrorKind::OverlappingImplementation),
            "{errors:?}"
        );
        assert_eq!(
            library.type_info.implementations().len(),
            implementation_count
        );
    }
}
