//! Static declarations share the native functions' macro-generated signatures.
use crate::foundations::types::{NativeType, Str, VecValue};
use compose_macros::interface;
use compose_typeinfo::semantic::DeclaredType;
use compose_typeinfo::{InterfaceName, TypeInfoBuilder, TypeInfoRegistry};

#[interface(name = "Display")]
pub trait ComposeDisplay {}
pub trait NativeInterface {
    const NAME: &'static str;
    fn interface_name() -> InterfaceName {
        InterfaceName::std(Self::NAME)
    }
}

/// Collect the default library's checked types and temporary Vec intrinsic.
pub fn standard_type_info() -> TypeInfoRegistry {
    let mut registry = TypeInfoBuilder::new();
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
    registry
        .finish()
        .expect("standard-library declarations must be valid")
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_typeinfo::{FunctionParameter, Receiver, TypeExpr};
    #[compose_macros::func]
    fn size(text: Str) -> usize {
        text.0.len()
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
            vec![FunctionParameter::new(None, false, DeclaredType::Str,)]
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
                true,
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
        assert!(!method.signature.parameters[1].mutable);
        assert_eq!(
            method.signature.parameters[1].ty,
            TypeExpr::Param(parameter)
        );
        assert_eq!(method.signature.result, TypeExpr::Unit);
        assert!(!definition.methods.iter().any(|m| m.name == "pop"));
    }
}
