use compose_typeinfo::semantic::DeclaredType as T;
use compose_typeinfo::{
    CallableSignature, DeclarationErrorKind, DeclarationPath, DefinitionKind, FieldDefinition,
    FunctionParameter, GenericParameter, ImplementationId, InterfaceImplementation,
    MethodDefinition, Receiver, TypeDefinition, TypeInfoBuilder, TypeName, TypeParameterId,
    VariantDefinition,
};

#[test]
fn nominal_definitions_preserve_generic_fields_variants_and_methods() -> Result<(), &'static str> {
    let parameter = TypeParameterId::fresh();
    let identity = TypeName::new("Container");
    let item = T::Param(parameter);
    let fields = vec![FieldDefinition {
        name: "value".into(),
        ty: item.clone(),
    }];
    let definition = TypeDefinition {
        identity: identity.clone(),
        parameters: vec![parameter],
        kind: DefinitionKind::Struct(fields.clone()),
        methods: vec![MethodDefinition {
            name: "replace".into(),
            receiver: Receiver::Mutable,
            signature: CallableSignature {
                bounds: vec![],
                bindings: vec![],
                type_parameters: vec![GenericParameter {
                    id: parameter,
                    name: "T".into(),
                }],
                parameters: vec![
                    FunctionParameter::new(
                        Some("self".into()),
                        T::App(identity.clone(), vec![item.clone()]),
                    ),
                    FunctionParameter::new(Some("value".into()), item.clone()),
                ],
                result: T::Unit,
            },
        }],
    };
    let sum = TypeDefinition {
        identity: TypeName::new("Maybe"),
        parameters: vec![parameter],
        kind: DefinitionKind::Enum(vec![
            VariantDefinition {
                name: "Some".into(),
                fields,
            },
            VariantDefinition {
                name: "None".into(),
                fields: vec![],
            },
        ]),
        methods: vec![],
    };
    assert_ne!(
        T::App(identity.clone(), vec![T::Int]),
        T::App(TypeName::new("Container"), vec![T::Int])
    );
    assert_eq!(definition.methods[0].signature.parameters[1].ty, item);
    let DefinitionKind::Enum(variants) = sum.kind else {
        return Err("expected an enum definition");
    };
    assert_eq!(variants[0].fields[0].ty, T::Param(parameter));
    assert_eq!(definition.identity, identity);
    Ok(())
}

#[test]
fn builder_links_recursive_definitions_before_validating_applications() {
    let identity = TypeName::new("Node");
    let mut builder = TypeInfoBuilder::new();
    builder.add_type(
        "Node",
        TypeDefinition {
            identity: identity.clone(),
            parameters: vec![],
            kind: DefinitionKind::Struct(vec![FieldDefinition {
                name: "next".into(),
                ty: T::App(identity.clone(), vec![]),
            }]),
            methods: vec![],
        },
        T::App(identity, vec![]),
    );

    let registry = builder.finish().expect("recursive declaration is valid");
    assert!(registry.type_by_name("Node").is_some());
}

#[test]
fn builder_reports_structured_declaration_invariant_failures() {
    let identity = TypeName::new("Container");
    let parameter = TypeParameterId::fresh();
    let escaped = TypeParameterId::fresh();
    let mut builder = TypeInfoBuilder::new();
    builder.add_type(
        "Container",
        TypeDefinition {
            identity: identity.clone(),
            parameters: vec![parameter, parameter],
            kind: DefinitionKind::Struct(vec![
                FieldDefinition {
                    name: "value".into(),
                    ty: T::Param(escaped),
                },
                FieldDefinition {
                    name: "value".into(),
                    ty: T::Int,
                },
            ]),
            methods: vec![MethodDefinition {
                name: "replace".into(),
                receiver: Receiver::Mutable,
                signature: CallableSignature {
                    bounds: vec![],
                    bindings: vec![],
                    type_parameters: vec![],
                    parameters: vec![FunctionParameter::new(Some("self".into()), T::Int)],
                    result: T::Unit,
                },
            }],
        },
        T::App(identity, vec![T::Param(parameter)]),
    );

    let errors = builder.finish().expect_err("declaration must be rejected");
    assert!(errors.iter().any(|error| {
        error.kind == DeclarationErrorKind::DuplicateBinder
            && error.path
                == [DeclarationPath::TypeParameter(
                    compose_typeinfo::TypeParameterSlot::from_index(1),
                )]
    }));
    assert!(errors.iter().any(|error| {
        error.kind == DeclarationErrorKind::UnboundParameter(escaped)
            && error.path == [DeclarationPath::Field("value".into())]
    }));
    assert!(
        errors
            .iter()
            .any(|error| { error.kind == DeclarationErrorKind::DuplicateField("value".into()) })
    );
    assert!(
        errors
            .iter()
            .any(|error| { error.kind == DeclarationErrorKind::ReceiverOwnerMismatch })
    );
}

#[test]
fn failed_incremental_registration_is_atomic() {
    let identity = TypeName::new("Thing");
    let mut registry = TypeInfoBuilder::new().finish().expect("empty registry");
    registry
        .register_type(
            "Thing",
            TypeDefinition {
                identity: identity.clone(),
                parameters: vec![],
                kind: DefinitionKind::Struct(vec![]),
                methods: vec![],
            },
            T::App(identity, vec![]),
        )
        .expect("first declaration");

    let second = TypeName::new("OtherThing");
    let errors = registry
        .register_type(
            "Thing",
            TypeDefinition {
                identity: second.clone(),
                parameters: vec![],
                kind: DefinitionKind::Struct(vec![]),
                methods: vec![],
            },
            T::App(second, vec![]),
        )
        .expect_err("duplicate export");
    assert!(
        errors
            .iter()
            .any(|error| error.kind == DeclarationErrorKind::DuplicateExport)
    );
    assert_eq!(registry.types().count(), 1);
}

#[test]
fn incremental_implementation_registration_returns_its_typed_identity() {
    let identity = TypeName::new("Marker");
    let mut builder = TypeInfoBuilder::new();
    builder.add_type(
        "Marker",
        TypeDefinition {
            identity: identity.clone(),
            parameters: vec![],
            kind: DefinitionKind::Interface,
            methods: vec![],
        },
        T::App(identity.clone(), vec![]),
    );
    let mut registry = builder.finish().expect("valid interface");

    let id = registry
        .register_implementation(InterfaceImplementation {
            target: T::Int,
            interface: T::App(identity, vec![]),
            bounds: vec![],
        })
        .expect("valid implementation");

    assert_eq!(id, ImplementationId::from_index(0));
    assert_eq!(registry.implementations().len(), 1);
}
