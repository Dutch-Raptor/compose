//! Static declarations share the native functions' macro-generated signatures.
//!
//! [`standard_type_info`] builds the checked declaration registry paired with the
//! default runtime library. Implement [`NativeInterface`] when adding a native
//! interface whose identity and ownership must be available to both layers.
use crate::foundations::types::{NativeType, Str, VecValue};
use compose_macros::interface;
use compose_typeinfo::semantic::DeclaredType;
use compose_typeinfo::{InterfaceName, TypeInfoBuilder, TypeInfoRegistry};

#[interface(name = "Display")]
pub trait ComposeDisplay {}
pub trait NativeInterface {
    const NAME: &'static str;
    const OWNER: &'static str;
    fn identity() -> compose_typeinfo::TypeName;
    fn parameter_count() -> usize {
        0
    }
    fn definition() -> compose_typeinfo::TypeDefinition {
        compose_typeinfo::TypeDefinition {
            identity: Self::identity(),
            parameters: (0..Self::parameter_count())
                .map(|_| compose_typeinfo::TypeParameterId::fresh())
                .collect(),
            kind: compose_typeinfo::DefinitionKind::Interface,
            methods: vec![],
        }
    }
    fn interface_name() -> InterfaceName {
        InterfaceName::std(Self::NAME)
    }
}

/// Collect the default library's checked types, interfaces, and functions.
pub fn standard_type_info() -> TypeInfoRegistry {
    let mut registry = TypeInfoBuilder::new();
    crate::interfaces::add_conversion_declarations(&mut registry);
    add_partial_equality(&mut registry);
    add_native_types(&mut registry);
    add_display(&mut registry);
    add_global_functions(&mut registry);
    registry
        .finish()
        .expect("standard-library declarations must be valid")
}

fn add_partial_equality(registry: &mut TypeInfoBuilder) {
    let equality = compose_typeinfo::semantic::partial_eq_definition();
    let application = DeclaredType::App(
        equality.identity.clone(),
        equality
            .parameters
            .iter()
            .copied()
            .map(DeclaredType::Param)
            .collect(),
    );
    registry.add_type("PartialEq", equality, application);
}

fn add_native_types(registry: &mut TypeInfoBuilder) {
    let definition = VecValue::definition();
    let ty = DeclaredType::App(
        definition.identity.clone(),
        definition
            .parameters
            .iter()
            .copied()
            .map(DeclaredType::Param)
            .collect(),
    );
    registry.set_vector(definition.identity.clone());
    registry.add_type("Vec", definition, ty);
    registry.add_type("String", Str::definition(), DeclaredType::Str);
}

fn add_display(registry: &mut TypeInfoBuilder) {
    let display = compose_typeinfo::semantic::display_identity();
    let display_ty = DeclaredType::App(display.clone(), vec![]);
    registry.add_type(
        "Display",
        compose_typeinfo::semantic::display_definition(),
        display_ty.clone(),
    );
    for target in [
        DeclaredType::Int,
        DeclaredType::Bool,
        DeclaredType::Str,
        DeclaredType::Unit,
    ] {
        registry.add_implementation(compose_typeinfo::InterfaceImplementation {
            interface: display_ty.clone(),
            target,
            bounds: vec![],
        });
    }
    let element = compose_typeinfo::TypeParameterId::fresh();
    registry.add_implementation(compose_typeinfo::InterfaceImplementation {
        interface: display_ty.clone(),
        target: DeclaredType::App(
            VecValue::definition().identity,
            vec![DeclaredType::Param(element)],
        ),
        bounds: vec![(
            DeclaredType::Param(element),
            display_ty,
            compose_typeinfo::EvidenceMode::Dynamic,
        )],
    });
}

fn add_global_functions(registry: &mut TypeInfoBuilder) {
    use crate::foundations::global_funcs::{assert, panic, print, println};
    use crate::foundations::types::func::NativeFunc;
    for data in [
        assert::data(),
        panic::data(),
        print::data(),
        println::data(),
    ] {
        registry.add_function(
            data.name,
            data.signature().expect("checked output callable").clone(),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_typeinfo::{FunctionParameter, Receiver, TypeExpr};
    #[compose_macros::func]
    fn size(text: Str) -> usize {
        text.0.chars().count()
    }

    #[test]
    fn custom_library_publishes_runtime_and_checker_declarations_together() {
        let mut library = crate::Library::empty();
        library.define_native_type::<Str>();
        library.define_native_function::<size>();
        assert!(library.global.scope().get("size").is_some());
        assert!(library.global.scope().get("String").is_some());
        assert_eq!(
            library.type_info.function("size").expect("size").parameters,
            vec![FunctionParameter::new(None, DeclaredType::Str)]
        );
        assert_eq!(
            library.type_info.function("size").expect("size").result,
            DeclaredType::Int
        );
        assert_eq!(
            library
                .type_info
                .type_by_name("String")
                .expect("String")
                .ty(),
            &DeclaredType::Str
        );
    }
    #[test]
    fn native_vec_metadata_preserves_element_identity_and_mutability() {
        let registry = standard_type_info();
        let definition = registry.type_by_name("Vec").expect("Vec").definition();
        let method = definition
            .methods
            .iter()
            .find(|m| m.name == "push")
            .expect("push");
        assert_eq!(method.receiver, Receiver::Mutable);
        let parameter = method.signature.type_parameters[0].id;
        assert_eq!(
            method.signature.parameters[0],
            FunctionParameter::new(
                Some("self".into()),
                TypeExpr::App(
                    definition.identity.clone(),
                    vec![TypeExpr::Param(parameter)]
                ),
            )
        );
        assert_eq!(
            method.signature.parameters[1].name.as_deref(),
            Some("value")
        );
        assert_eq!(
            method.signature.parameters[1].ty,
            TypeExpr::Param(parameter)
        );
        assert_eq!(method.signature.result, TypeExpr::Unit);
        assert!(!definition.methods.iter().any(|m| m.name == "pop"));
    }
}
