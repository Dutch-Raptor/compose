//! Imports portable library contracts into the resolved declaration namespace.

use super::{
    BTreeMap, BTreeSet, DeclaredSignature, DeclaredType, LibraryDeclarations, Member, NameResolver,
    SymbolKind, TypeParameterId,
};

/// Convert a phase-independent library type into a checker declaration type.
fn import_library_type(ty: &compose_typeinfo::semantic::DeclaredType) -> DeclaredType {
    ty.map_leaves(
        &mut crate::declared::unreachable_leaf,
        &mut crate::declared::unreachable_leaf,
    )
}

/// Convert a library callable while preserving its parameter and bound identities.
fn import_library_signature(signature: &compose_typeinfo::CallableSignature) -> DeclaredSignature {
    DeclaredSignature {
        type_parameters: signature
            .type_parameters
            .iter()
            .map(|parameter| parameter.id)
            .collect(),
        parameters: signature
            .parameters
            .iter()
            .map(|parameter| parameter.map_type(import_library_type(&parameter.ty)))
            .collect(),
        result: import_library_type(&signature.result),
        bounds: signature
            .bounds
            .iter()
            .map(|(ty, interface, mode)| {
                (
                    import_library_type(ty),
                    import_library_type(interface),
                    *mode,
                )
            })
            .collect(),
        bindings: signature
            .bindings
            .iter()
            .map(|binding| compose_typeinfo::semantic::AssociatedBinding {
                projection: binding.projection.map(import_library_type),
                ty: import_library_type(&binding.ty),
            })
            .collect(),
    }
}

/// Register library symbols with the resolver and retain their portable declarations.
///
/// Native type parameters are registered before name resolution so source and
/// library declarations share one symbol table. Language primitive aliases are
/// added here as the minimal environment that survives an empty library.
pub(super) fn register_library_declarations(
    resolver: &mut NameResolver<'_, '_>,
    registry: &compose_typeinfo::TypeInfoRegistry,
) -> LibraryDeclarations {
    let mut types = BTreeMap::new();
    let mut signatures = BTreeMap::new();
    let mut members = Vec::new();
    let mut interface_self = std::collections::HashMap::new();
    let binder_groups = library_binder_groups(registry);

    for (name, registered) in registry.types() {
        let symbol = resolver.register_builtin(name, SymbolKind::Type);
        types.insert(symbol, import_library_type(registered.ty()));
        for method in &registered.definition().methods {
            for (subject, interface, _) in &method.signature.bounds {
                if let (
                    compose_typeinfo::TypeExpr::Param(parameter),
                    compose_typeinfo::TypeExpr::App(identity, _),
                ) = (subject, interface)
                    && identity == &registered.definition().identity
                {
                    interface_self.insert(identity.clone(), *parameter);
                }
            }
            for parameter in &method.signature.type_parameters {
                resolver.register_native_parameter(parameter.id, &parameter.name);
            }
            let symbol = resolver.register_builtin_member(&format!("{name}::{}", method.name));
            signatures.insert(symbol, import_library_signature(&method.signature));
            members.push(Member {
                owner: import_library_type(registered.ty()),
                name: method.name.clone(),
                symbol,
                receiver: method.receiver,
                extension: None,
            });
        }
    }

    for (name, signature) in registry.functions() {
        for parameter in &signature.type_parameters {
            resolver.register_native_parameter(parameter.id, &parameter.name);
        }
        let symbol = resolver.register_builtin_function(name);
        signatures.insert(symbol, import_library_signature(signature));
    }

    for (name, ty) in [
        ("Int", DeclaredType::Int),
        ("int", DeclaredType::Int),
        ("Bool", DeclaredType::Bool),
        ("bool", DeclaredType::Bool),
        ("String", DeclaredType::Str),
        ("Unit", DeclaredType::Unit),
        ("unit", DeclaredType::Unit),
    ] {
        types.insert(resolver.register_builtin(name, SymbolKind::Type), ty);
    }

    let interfaces = registry
        .types()
        .filter(|(_, registered)| {
            matches!(
                registered.definition().kind,
                compose_typeinfo::DefinitionKind::Interface
            )
        })
        .map(|(_, registered)| registered.definition().identity.clone())
        .collect();
    let implementations = registry
        .implementations()
        .iter()
        .map(|implementation| compose_typeinfo::InterfaceImplementation {
            interface: import_library_type(&implementation.interface),
            target: import_library_type(&implementation.target),
            bounds: implementation
                .bounds
                .iter()
                .map(|(target, interface, mode)| {
                    (
                        import_library_type(target),
                        import_library_type(interface),
                        *mode,
                    )
                })
                .collect(),
        })
        .collect();

    LibraryDeclarations {
        binder_groups,
        types,
        signatures,
        members,
        interface_self,
        interfaces,
        implementations,
        vector: registry.vector().cloned(),
    }
}

/// Returns library declaring groups before any signatures inherit them.
fn library_binder_groups(
    registry: &compose_typeinfo::TypeInfoRegistry,
) -> Vec<Vec<TypeParameterId>> {
    let mut groups: Vec<_> = registry
        .types()
        .map(|(_, ty)| ty.definition().parameters.clone())
        .collect();
    for (_, registered) in registry.types() {
        for method in &registered.definition().methods {
            groups.push(
                method
                    .signature
                    .type_parameters
                    .iter()
                    .map(|parameter| parameter.id)
                    .collect(),
            );
        }
    }
    for (_, signature) in registry.functions() {
        groups.push(
            signature
                .type_parameters
                .iter()
                .map(|parameter| parameter.id)
                .collect(),
        );
    }
    for implementation in registry.implementations() {
        let mut parameters = BTreeSet::new();
        compose_typeinfo::coherence::parameters(&implementation.target, &mut |id| {
            parameters.insert(id);
        });
        compose_typeinfo::coherence::parameters(&implementation.interface, &mut |id| {
            parameters.insert(id);
        });
        groups.push(parameters.into_iter().collect());
    }
    groups
}
