#![allow(
    clippy::unwrap_used,
    clippy::panic,
    reason = "contract fixtures fail immediately when setup or verification fails"
)]

use compose_ir::{emit, hir, verify::verify_hir};
use compose_types::check_checked_program;

#[test]
fn verifier_rejects_foreign_implementation_and_bound_evidence() {
    let mut program = program("interface Marker {} fn called() {} fn main() { called(); }");
    let interface = program.interfaces.iter().find(|interface| matches!(program.types.get(interface.ty), Some(compose_ir::TypeKind::Nominal { name, .. }) if name.contains("Marker"))).unwrap().ty;
    let target = program.types.intern(compose_ir::TypeKind::Int);
    let callee = program
        .functions
        .make_mut()
        .iter_mut()
        .find(|function| function.name.ends_with("::called"))
        .unwrap();
    callee.evidence_parameters.push(hir::EvidenceRequirement {
        target,
        interface,
        concrete: true,
    });
    let invalid = [
        hir::EvidencePlan::Static {
            implementation: compose_ir::ImplementationId::from_index(program.implementations.len()),
            type_arguments: ecow::eco_vec![],
            arguments: ecow::eco_vec![],
        },
        hir::EvidencePlan::Parameter {
            index: compose_ir::EvidenceParameterSlot::from_index(0),
            target,
            interface,
        },
    ];
    for plan in invalid {
        for node in program
            .functions
            .make_mut()
            .iter_mut()
            .flat_map(|function| function.regions.make_mut().iter_mut())
            .flat_map(|region| region.nodes.make_mut().iter_mut())
        {
            if let hir::NodeKind::Call { evidence, .. } = &mut node.kind {
                *evidence = ecow::eco_vec![plan.clone()];
            }
        }
        assert!(
            verify_hir(&program)
                .unwrap_err()
                .message
                .contains("out of range")
        );
    }
}

/// Emits one complete source fixture through the valid-program boundary.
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

#[test]
fn inherited_binders_keep_declaring_groups_across_method_calls() {
    let program = program(
        "class Holder<T> { value: T } impl<T> Holder<T> { fn get(self) -> T { self.value } fn choose<U>(self, other: U) -> U { other } } fn main() { let holder = Holder { value: 1 }; let first = holder.get(); let second = holder.choose(true); }",
    );
    verify_hir(&program).unwrap();
    let get = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::get"))
        .unwrap();
    let choose = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::choose"))
        .unwrap();
    assert_eq!(get.type_parameters[0], choose.type_parameters[0]);
    let owners: Vec<_> = choose
        .type_parameters
        .iter()
        .map(|parameter| match program.types.get(*parameter).unwrap() {
            compose_ir::TypeKind::Parameter { owner, index, .. } => {
                assert_eq!(index.index(), 0);
                *owner
            }
            _ => panic!("generic parameter type required"),
        })
        .collect();
    assert_ne!(owners[0], owners[1]);
}

#[test]
fn associated_calls_use_the_checked_member_selection() {
    let program = program(
        "class Factory {} impl Factory { fn make(value: Int) -> Int { value } } fn main() { let value = Factory::make(1); }",
    );
    verify_hir(&program).unwrap();
    let main = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::main"))
        .unwrap();
    assert!(
        main.regions
            .iter()
            .flat_map(|region| &region.nodes)
            .any(|node| matches!(
                &node.kind,
                hir::NodeKind::Call {
                    target: hir::CallTarget::Function(_),
                    ..
                }
            ))
    );
}

#[test]
fn external_calls_retain_linkage_and_reject_unknown_declarations() {
    let mut program = program("fn main() { assert(true); }");
    let external = program
        .externals
        .iter()
        .find(|declaration| declaration.name == "assert")
        .unwrap();
    assert!(matches!(
        program.types.get(external.signature),
        Some(compose_ir::TypeKind::Function { .. })
    ));
    let serialized = serde_json::to_string(&program).unwrap();
    let restored: hir::Program = serde_json::from_str(&serialized).unwrap();
    verify_hir(&restored).unwrap();
    let unknown = compose_ir::ExternalDeclarationId::from_index(program.externals.len());
    for node in program
        .functions
        .make_mut()
        .iter_mut()
        .flat_map(|function| function.regions.make_mut().iter_mut())
        .flat_map(|region| region.nodes.make_mut().iter_mut())
    {
        if let hir::NodeKind::Call {
            target: hir::CallTarget::External { declaration },
            ..
        } = &mut node.kind
        {
            *declaration = unknown;
        }
    }
    assert!(
        verify_hir(&program)
            .unwrap_err()
            .message
            .contains("external declaration is out of range")
    );
}
