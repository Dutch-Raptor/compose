use compose_typeinfo::{
    FunctionParameter as Parameter, InterfaceImplementation, SymbolId, TypeExpr, TypeName,
    TypeParameterId,
};
use std::convert::Infallible;

type Type = TypeExpr<Infallible, Infallible>;

fn implementation(target: Type, interface: &TypeName) -> InterfaceImplementation<Type> {
    InterfaceImplementation {
        target,
        interface: Type::App(interface.clone(), vec![]),
        bounds: vec![],
    }
}

#[test]
fn generic_callable_overlap_ignores_positional_labels() {
    let interface = TypeName::new("I");
    let binder = TypeParameterId::from_symbol(SymbolId::fresh());
    let a = Type::Fn(
        vec![Parameter::new(Some("left".into()), Type::Param(binder))],
        Box::new(Type::Unit),
    );
    let b = Type::Fn(
        vec![Parameter::new(Some("right".into()), Type::Int)],
        Box::new(Type::Unit),
    );
    assert!(compose_typeinfo::coherence::implementations_overlap(
        &implementation(a, &interface),
        &implementation(b, &interface)
    ));
}

#[test]
fn optional_named_alignment_is_order_independent_but_label_sensitive() {
    let a = vec![
        Parameter::optional("x".into(), Type::Int),
        Parameter::optional("y".into(), Type::Bool),
    ];
    let b = vec![a[1].clone(), a[0].clone()];
    let pairs =
        compose_typeinfo::semantic::align_parameters(&a, &b).expect("compatible named slots");
    assert_eq!(pairs[0].actual_slot.index(), 1);
    assert_eq!(pairs[1].actual_slot.index(), 0);
    assert_eq!(
        Type::Fn(a.clone(), Box::new(Type::Unit)),
        Type::Fn(b, Box::new(Type::Unit))
    );
    let other = vec![Parameter::optional("z".into(), Type::Int), a[1].clone()];
    assert!(compose_typeinfo::semantic::align_parameters(&a, &other).is_none());
    let duplicates = vec![a[0].clone(), a[0].clone()];
    assert!(compose_typeinfo::semantic::align_parameters(&a, &duplicates).is_none());
}
