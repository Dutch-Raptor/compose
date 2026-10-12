#![allow(
    clippy::unwrap_used,
    clippy::panic,
    reason = "checked emission fixtures fail immediately when setup or verification fails"
)]

use compose_ir::{emit, hir, verify::verify_hir};
use compose_types::check_checked_program;

/// Emits and verifies a complete checked source fixture.
fn program(source: &str) -> hir::Program {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint("main.cmps", source)
        .build()
        .unwrap();
    let checked = check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));
    emit::emit(&emit::Input::new(&checked)).unwrap()
}

/// Returns each call's witnesses in one emitted function.
fn proofs<'a>(program: &'a hir::Program, name: &str) -> Vec<&'a hir::EvidencePlan> {
    program
        .functions
        .iter()
        .find(|function| function.name.ends_with(name))
        .unwrap()
        .regions
        .iter()
        .flat_map(|region| &region.nodes)
        .flat_map(|node| match &node.kind {
            hir::NodeKind::Call { evidence, .. } => evidence.iter(),
            _ => [].iter(),
        })
        .collect()
}

#[test]
fn calls_preserve_static_forwarded_and_existential_proofs() {
    let program = program(concat!(
        "fn keep<T>(value: T) -> T where T: Display { value } ",
        "fn forward<T>(value: T) -> T where T: Display { keep(value) } ",
        "fn erased(value: Display) -> Display { keep(value) } ",
        "fn main() { forward(1); }",
    ));
    assert!(matches!(
        proofs(&program, "::main").as_slice(),
        [hir::EvidencePlan::Static { .. }]
    ));
    assert!(
        matches!(proofs(&program, "::forward").as_slice(), [hir::EvidencePlan::Parameter { index, .. }] if index.index() == 0)
    );
    assert!(matches!(
        proofs(&program, "::erased").as_slice(),
        [hir::EvidencePlan::Dynamic { .. }]
    ));
    verify_hir(&program).unwrap();
}

#[test]
fn packing_retains_nested_generic_implementation_substitutions() {
    let program = program(concat!(
        "interface Named { fn name(self) -> String; } ",
        "class Wrapper<T> { value: T } ",
        "impl<T> Named for Wrapper<T> where T: Display { fn name(self) -> String { self.value.display() } } ",
        "fn main() { let named: Named = Wrapper { value: 1 }; named.name(); }",
    ));
    let pack = program
        .functions
        .iter()
        .flat_map(|function| &function.regions)
        .flat_map(|region| &region.nodes)
        .find_map(|node| match &node.kind {
            hir::NodeKind::PackInterface { evidence, .. } => Some(evidence),
            _ => None,
        })
        .unwrap();
    assert!(
        matches!(pack, hir::EvidencePlan::Static { type_arguments, arguments, .. }
        if type_arguments.len() == 1 && matches!(arguments.as_slice(), [hir::EvidencePlan::Static { .. }]))
    );
    assert!(matches!(
        proofs(&program, "::name").as_slice(),
        [hir::EvidencePlan::Parameter { .. }]
    ));
    assert!(matches!(
        proofs(&program, "::main").as_slice(),
        [hir::EvidencePlan::Dynamic { .. }]
    ));
    let serialized = serde_json::to_string(&program).unwrap();
    let roundtrip: hir::Program = serde_json::from_str(&serialized).unwrap();
    verify_hir(&roundtrip).unwrap();
    assert_eq!(
        compose_ir::print::hir(&program).to_string(),
        compose_ir::print::hir(&roundtrip).to_string()
    );
}

#[test]
fn interface_dispatch_retains_overrides_defaults_and_concrete_associated_calls() {
    let program = program(concat!(
        "interface Named { fn name(self) -> String; fn label(self) -> String { let other = Self::make(self); other.name() } concrete fn make(value: Self) -> Self; } ",
        "class Label {} ",
        "impl Named for Label { fn name(self) -> String { \"label\" } fn make(value: Self) -> Self { value } } ",
        "fn generic<T>(value: T) -> String where T: Named { value.label() } ",
        "fn main() { let label = Label::make(Label {}); generic(label); }",
    ));
    let interface = program
        .interfaces
        .iter()
        .find(|interface| {
            interface
                .callables
                .iter()
                .any(|method| method.name == "label")
        })
        .unwrap();
    assert_eq!(interface.callables.len(), 3);
    assert_eq!(interface.methods.len(), 2);
    assert!(
        interface
            .callables
            .iter()
            .find(|method| method.name == "make")
            .unwrap()
            .vtable_slot
            .is_none()
    );
    let implementation = program
        .implementations
        .iter()
        .find(|implementation| {
            implementation
                .methods
                .iter()
                .any(|body| matches!(body, hir::MethodBody::Default))
        })
        .unwrap();
    assert!(matches!(
        implementation.methods.as_slice(),
        [
            hir::MethodBody::Function { .. },
            hir::MethodBody::Default,
            hir::MethodBody::Function { .. }
        ]
    ));
    assert!(
        program
            .functions
            .iter()
            .flat_map(|function| &function.regions)
            .flat_map(|region| &region.nodes)
            .any(|node| matches!(
                &node.kind,
                hir::NodeKind::Call {
                    target: hir::CallTarget::Interface { .. },
                    ..
                }
            ))
    );
}

#[test]
fn associated_call_bounds_are_separate_from_result_packing() {
    let program = program(concat!(
        "interface Marker {} class Item {} impl Marker for Item {} ",
        "impl Item { fn make<T>(value: T) -> Item where T: Display { Item {} } } ",
        "fn main() { let marker: Marker = Item::make(1); }",
    ));
    assert!(matches!(
        proofs(&program, "::main").as_slice(),
        [hir::EvidencePlan::Static { .. }]
    ));
    let nodes: Vec<_> = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::main"))
        .unwrap()
        .regions
        .iter()
        .flat_map(|region| &region.nodes)
        .collect();
    assert_eq!(
        nodes
            .iter()
            .filter(|node| matches!(node.kind, hir::NodeKind::PackInterface { .. }))
            .count(),
        1
    );
}

#[test]
fn implementation_binders_and_generic_method_forwarding_keep_declared_order() {
    let program = program(concat!(
        "interface Read<A, B> { fn read(self) -> B; } ",
        "class Pair<T, U> { first: T, second: U } ",
        "impl<U, T> Read<U, T> for Pair<T, U> { fn read(self) -> T { self.first } } ",
        "interface Choose { concrete fn choose<U>(self, other: U) -> U where U: Display; } ",
        "impl<T, U> Choose for Pair<T, U> where T: Display { fn choose<V>(self, other: V) -> V where V: Display { other } } ",
        "fn main() { let pair = Pair { first: 1, second: true }; pair.choose(2); let reader: Read<Bool, Int> = pair; reader.read(); }",
    ));
    verify_hir(&program).unwrap();
    let implementation = program.implementations.iter().find(|implementation|
        implementation.methods.iter().any(|body| matches!(body, hir::MethodBody::Function { evidence_arguments, .. } if evidence_arguments.len() == 2))).unwrap();
    assert!(
        matches!(implementation.methods.as_slice(), [hir::MethodBody::Function { evidence_arguments, .. }]
        if evidence_arguments.iter().any(|source| matches!(source, hir::MethodEvidenceSource::Implementation(_)))
            && evidence_arguments.iter().any(|source| matches!(source, hir::MethodEvidenceSource::Call(_))))
    );
    let pack = program
        .functions
        .iter()
        .flat_map(|function| &function.regions)
        .flat_map(|region| &region.nodes)
        .find_map(|node| match &node.kind {
            hir::NodeKind::PackInterface {
                evidence: hir::EvidencePlan::Static { type_arguments, .. },
                ..
            } => Some(type_arguments),
            _ => None,
        })
        .unwrap();
    assert_eq!(
        program.types.get(pack[0]),
        Some(&compose_ir::TypeKind::Bool)
    );
    assert_eq!(program.types.get(pack[1]), Some(&compose_ir::TypeKind::Int));
}

#[test]
fn constrained_interface_well_formedness_does_not_add_call_witness_slots() {
    let program = program(concat!(
        "interface Read<T> where T: Display { fn read(self) -> T; } ",
        "class Holder<T> { value: T } ",
        "impl<T> Read<T> for Holder<T> where T: Display { fn read(self) -> T { self.value } } ",
        "fn read<H, T>(holder: H) -> T where H: Read<T>, T: Display { holder.read() } ",
        "fn main() { let result: Int = read(Holder { value: 1 }); }",
    ));
    verify_hir(&program).unwrap();
    assert_eq!(proofs(&program, "::main").len(), 2);
}

#[test]
fn source_overrides_retain_named_argument_permutations() {
    let program = program(concat!(
        "interface Select { fn select(self, count: Int = 1, flag: Bool = true) -> Int; } ",
        "class Item {} impl Select for Item { fn select(self, flag: Bool = false, count: Int = 2) -> Int { count } } ",
        "fn main() { Item {}.select(flag: true, count: 3); }",
    ));
    let slots = program
        .implementations
        .iter()
        .flat_map(|implementation| &implementation.methods)
        .find_map(|body| match body {
            hir::MethodBody::Function { argument_slots, .. } if argument_slots.len() == 3 => {
                Some(argument_slots)
            }
            _ => None,
        })
        .unwrap();
    assert_eq!(
        slots.iter().map(|slot| slot.index()).collect::<Vec<_>>(),
        vec![0, 2, 1]
    );
}

#[test]
fn forged_call_witnesses_and_interface_slots_are_rejected() {
    let original = program(concat!(
        "interface Named { fn name(self) -> String; } class Item {} ",
        "impl Named for Item { fn name(self) -> String { \"item\" } } ",
        "fn read<T>(value: T) -> String where T: Named { value.name() } ",
        "fn main() { let item: Named = Item {}; read(item); }",
    ));
    let mut missing = original.clone();
    for node in missing
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
        .flat_map(|region| region.nodes.make_mut())
    {
        if let hir::NodeKind::Call { evidence, .. } = &mut node.kind {
            evidence.clear();
        }
    }
    assert!(
        verify_hir(&missing)
            .unwrap_err()
            .message
            .contains("evidence count")
    );

    let mut foreign_slot = original.clone();
    for node in foreign_slot
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
        .flat_map(|region| region.nodes.make_mut())
    {
        if let hir::NodeKind::Call {
            target: hir::CallTarget::Interface { slot, .. },
            ..
        } = &mut node.kind
        {
            *slot = compose_ir::InterfaceMethodSlot::from_index(100);
        }
    }
    assert!(
        verify_hir(&foreign_slot)
            .unwrap_err()
            .message
            .contains("method slot")
    );

    let mut wrong_bound = original;
    let wrong = wrong_bound.types.intern(compose_ir::TypeKind::Bool);
    for proof in wrong_bound
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
        .flat_map(|region| region.nodes.make_mut())
        .flat_map(|node| match &mut node.kind {
            hir::NodeKind::Call { evidence, .. } => evidence.make_mut(),
            _ => &mut [],
        })
    {
        if let hir::EvidencePlan::Parameter { target, .. } = proof {
            *target = wrong;
        }
    }
    assert!(
        verify_hir(&wrong_bound)
            .unwrap_err()
            .message
            .contains("bound evidence target")
    );
}

#[test]
fn forged_packing_operands_and_method_bodies_are_rejected() {
    let original = program(concat!(
        "interface Named { fn name(self) -> String; } class Item {} ",
        "impl Named for Item { fn name(self) -> String { \"item\" } } ",
        "fn read<T>(value: T) -> String where T: Named { value.name() } ",
        "fn main() { let item: Named = Item {}; read(item); }",
    ));
    let mut future_operand = original.clone();
    for region in future_operand
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
    {
        for (index, node) in region.nodes.make_mut().iter_mut().enumerate() {
            if let hir::NodeKind::PackInterface { value, .. } = &mut node.kind {
                *value = compose_ir::NodeId::from_index(index);
            }
        }
    }
    assert!(
        verify_hir(&future_operand)
            .unwrap_err()
            .message
            .contains("prior node")
    );

    let mut foreign_body = original;
    let limit = foreign_body.functions.len();
    for body in foreign_body
        .implementations
        .make_mut()
        .iter_mut()
        .flat_map(|implementation| implementation.methods.make_mut())
    {
        if let hir::MethodBody::Function { function, .. } = body {
            *function = compose_ir::HirFunctionId::from_index(limit);
        }
    }
    assert!(
        verify_hir(&foreign_body)
            .unwrap_err()
            .message
            .contains("body is out of range")
    );
}

#[test]
fn static_proof_substitutions_and_body_forwarding_are_verified() {
    let original = program(concat!(
        "interface Named { fn name(self) -> String; } class Wrapper<T> { value: T } ",
        "impl<T> Named for Wrapper<T> where T: Display { fn name(self) -> String { self.value.display() } } ",
        "fn main() { let item: Named = Wrapper { value: 1 }; }",
    ));
    let mut wrong_substitution = original.clone();
    let wrong = wrong_substitution.types.intern(compose_ir::TypeKind::Bool);
    for node in wrong_substitution
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
        .flat_map(|region| region.nodes.make_mut())
    {
        if let hir::NodeKind::PackInterface {
            evidence: hir::EvidencePlan::Static { type_arguments, .. },
            ..
        } = &mut node.kind
        {
            type_arguments.make_mut()[0] = wrong;
        }
    }
    assert!(
        verify_hir(&wrong_substitution)
            .unwrap_err()
            .message
            .contains("required applied relationship")
    );
    let mut wrong_route = original;
    for body in wrong_route
        .implementations
        .make_mut()
        .iter_mut()
        .flat_map(|implementation| implementation.methods.make_mut())
    {
        if let hir::MethodBody::Function {
            evidence_arguments, ..
        } = body
            && !evidence_arguments.is_empty()
        {
            evidence_arguments.make_mut()[0] = hir::MethodEvidenceSource::Implementation(
                compose_ir::EvidenceParameterSlot::from_index(100),
            );
        }
    }
    assert!(
        verify_hir(&wrong_route)
            .unwrap_err()
            .message
            .contains("witness slot is out of range")
    );
}

#[test]
fn erased_witnesses_cannot_dispatch_concrete_interface_methods() {
    let mut program = program(concat!(
        "interface Make { concrete fn make() -> Self; } class Item {} ",
        "impl Make for Item { fn make() -> Self { Item {} } } ",
        "fn main() { Item::make(); }",
    ));
    for node in program
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut())
        .flat_map(|region| region.nodes.make_mut())
    {
        if let hir::NodeKind::Call {
            target: hir::CallTarget::Interface { interface, .. },
            evidence,
            ..
        } = &mut node.kind
        {
            evidence.make_mut()[0] = hir::EvidencePlan::Dynamic {
                interface: *interface,
            };
        }
    }
    assert!(
        verify_hir(&program)
            .unwrap_err()
            .message
            .contains("concrete requirement")
    );
}

#[test]
fn deferred_interface_results_are_not_repacked() {
    let program = program(concat!(
        "interface Named { fn name(self) -> String; } class Item {} ",
        "impl Named for Item { fn name(self) -> String { \"item\" } } ",
        "class Producer {} impl Producer { fn get(self) -> Named { Item {} } } ",
        "fn consume(value: Named) -> String { value.name() } ",
        "fn main() { consume(Producer {}.get()); }",
    ));
    let main = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::main"))
        .unwrap();
    assert!(
        !main
            .regions
            .iter()
            .flat_map(|region| &region.nodes)
            .any(|node| matches!(node.kind, hir::NodeKind::PackInterface { .. }))
    );
}
