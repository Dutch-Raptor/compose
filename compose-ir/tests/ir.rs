#![allow(
    clippy::panic,
    clippy::too_many_lines,
    clippy::unwrap_used,
    reason = "IR fixtures fail immediately on setup errors and remain inline so each invariant is visible in one test"
)]

use compose_ir::emit::TypeLowerer;
use compose_ir::hir;
use compose_ir::mir;
use compose_ir::print;
use compose_ir::verify::{verify_hir, verify_mir};
use compose_ir::{
    BlockId, FunctionParameter, HirFunctionId, LocalId, NodeId, ParameterMode, PlaceId, RegionId,
    TypeKind, ValueId,
};
use compose_typeinfo::{TypeName, TypeParameterId};
use ecow::eco_vec;

#[test]
fn verifies_and_prints_minimal_hir() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "root::main".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![hir::Region {
            nodes: eco_vec![],
            terminator: hir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });

    verify_hir(&program).unwrap();
    let text = print::hir(&program).to_string();
    assert!(text.contains("fn f0 root::main -> t0"), "{text}");
    assert!(text.contains("Return(None)"), "{text}");
}

#[test]
fn rejects_foreign_hir_region_identity() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "broken".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(1),
        regions: eco_vec![],
        source: None,
    });

    let error = verify_hir(&program).unwrap_err();
    assert!(error.message.contains("entry region"), "{error}");
}

#[test]
fn verifies_and_prints_minimal_mir() {
    let mut program = mir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    program.functions.push(mir::Function {
        name: "root::main".into(),
        parameters: eco_vec![],
        result: unit,
        places: eco_vec![],
        entry: BlockId::from_index(0),
        blocks: eco_vec![mir::BasicBlock {
            operations: eco_vec![],
            terminator: mir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });

    verify_mir(&program).unwrap();
    let text = print::mir(&program).to_string();
    assert!(text.contains("fn m0 root::main -> t0"), "{text}");
    assert!(text.contains("Return(None)"), "{text}");
}

#[test]
fn rejects_foreign_mir_block_identity() {
    let mut program = mir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    program.functions.push(mir::Function {
        name: "broken".into(),
        parameters: eco_vec![],
        result: unit,
        places: eco_vec![],
        entry: BlockId::from_index(1),
        blocks: eco_vec![],
        source: None,
    });

    let error = verify_mir(&program).unwrap_err();
    assert!(error.message.contains("entry block"), "{error}");
}

#[test]
fn verifier_distinguishes_initialization_from_reassignment() {
    let mut hir = hir::Program::default();
    let unit = hir.types.intern(TypeKind::Unit);
    let int = hir.types.intern(TypeKind::Int);
    hir.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "broken".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![hir::Local {
            name: Some("value".into()),
            ty: int,
            mutable: false,
            source: None,
        }],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![hir::Region {
            nodes: eco_vec![
                hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Int(1),
                    source: None,
                },
                hir::Node {
                    ty: unit,
                    kind: hir::NodeKind::Store {
                        place: hir::Place::Local(LocalId::from_index(0)),
                        value: NodeId::from_index(0),
                    },
                    source: None,
                },
            ],
            terminator: hir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });
    assert!(
        verify_hir(&hir)
            .unwrap_err()
            .message
            .contains("immutable local")
    );

    let mut mir = mir::Program::default();
    let unit = mir.types.intern(TypeKind::Unit);
    let int = mir.types.intern(TypeKind::Int);
    mir.functions.push(mir::Function {
        name: "broken".into(),
        parameters: eco_vec![],
        result: unit,
        places: eco_vec![mir::Place {
            name: Some("value".into()),
            ty: int,
            mutable: false,
            kind: mir::PlaceKind::Local,
        }],
        entry: BlockId::from_index(0),
        blocks: eco_vec![mir::BasicBlock {
            operations: eco_vec![
                mir::Operation {
                    ty: int,
                    kind: mir::OperationKind::Int(1),
                    impact: mir::Impact::Pure,
                    source: None,
                },
                mir::Operation {
                    ty: unit,
                    kind: mir::OperationKind::Store {
                        place: PlaceId::from_index(0),
                        value: ValueId::from_index(0),
                    },
                    impact: mir::Impact::Write,
                    source: None,
                },
            ],
            terminator: mir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });
    assert!(
        verify_mir(&mir)
            .unwrap_err()
            .message
            .contains("immutable place")
    );
}

#[test]
fn rejects_hir_nodes_whose_declared_type_disagrees_with_their_semantics() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    let int = program.types.intern(TypeKind::Int);
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "broken".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![hir::Region {
            nodes: eco_vec![hir::Node {
                ty: int,
                kind: hir::NodeKind::Bool(true),
                source: None,
            }],
            terminator: hir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });

    let error = verify_hir(&program).unwrap_err();
    assert!(error.message.contains("boolean literal"), "{error}");
}

#[test]
fn rejects_mir_values_used_across_control_flow_edges() {
    let mut program = mir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    let boolean = program.types.intern(TypeKind::Bool);
    program.functions.push(mir::Function {
        name: "broken".into(),
        parameters: eco_vec![],
        result: unit,
        places: eco_vec![],
        entry: BlockId::from_index(0),
        blocks: eco_vec![
            mir::BasicBlock {
                operations: eco_vec![mir::Operation {
                    ty: boolean,
                    kind: mir::OperationKind::Bool(true),
                    impact: mir::Impact::Pure,
                    source: None,
                }],
                terminator: mir::Terminator::Goto(BlockId::from_index(1)),
                source: None,
            },
            mir::BasicBlock {
                operations: eco_vec![],
                terminator: mir::Terminator::Branch {
                    condition: ValueId::from_index(0),
                    then_block: BlockId::from_index(2),
                    else_block: BlockId::from_index(2),
                },
                source: None,
            },
            mir::BasicBlock {
                operations: eco_vec![],
                terminator: mir::Terminator::Return(None),
                source: None,
            },
        ],
        source: None,
    });

    let error = verify_mir(&program).unwrap_err();
    assert!(error.message.contains("in this block"), "{error}");
}

#[test]
fn verifies_indirect_calls_with_normalized_variadics_and_defaults() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    let int = program.types.intern(TypeKind::Int);
    let signature = program.types.intern(TypeKind::Function {
        parameters: eco_vec![
            FunctionParameter {
                name: None,
                ty: int,
                mode: ParameterMode::Positional,
            },
            FunctionParameter {
                name: None,
                ty: int,
                mode: ParameterMode::Variadic,
            },
            FunctionParameter {
                name: Some("fallback".into()),
                ty: int,
                mode: ParameterMode::OptionalNamed,
            },
        ],
        result: unit,
    });
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "callee".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![
            hir::Local {
                name: Some("first".into()),
                ty: int,
                mutable: false,
                source: None,
            },
            hir::Local {
                name: Some("rest".into()),
                ty: int,
                mutable: false,
                source: None,
            },
            hir::Local {
                name: Some("fallback".into()),
                ty: int,
                mutable: false,
                source: None,
            },
        ],
        parameters: eco_vec![
            hir::Parameter {
                name: Some("first".into()),
                local: LocalId::from_index(0),
                ty: int,
                mode: ParameterMode::Positional,
                default: None,
            },
            hir::Parameter {
                name: Some("rest".into()),
                local: LocalId::from_index(1),
                ty: int,
                mode: ParameterMode::Variadic,
                default: None,
            },
            hir::Parameter {
                name: Some("fallback".into()),
                local: LocalId::from_index(2),
                ty: int,
                mode: ParameterMode::OptionalNamed,
                default: Some(RegionId::from_index(1)),
            },
        ],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![
            hir::Region {
                nodes: eco_vec![],
                terminator: hir::Terminator::Return(None),
                source: None,
            },
            hir::Region {
                nodes: eco_vec![hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Int(4),
                    source: None,
                }],
                terminator: hir::Terminator::Yield(NodeId::from_index(0)),
                source: None,
            },
        ],
        source: None,
    });
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "caller".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![hir::Region {
            nodes: eco_vec![
                hir::Node {
                    ty: signature,
                    kind: hir::NodeKind::Closure {
                        function: HirFunctionId::from_index(0),
                        captures: eco_vec![],
                    },
                    source: None,
                },
                hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Int(1),
                    source: None,
                },
                hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Int(2),
                    source: None,
                },
                hir::Node {
                    ty: unit,
                    kind: hir::NodeKind::Call {
                        target: hir::CallTarget::Indirect(NodeId::from_index(0)),
                        type_arguments: eco_vec![],
                        arguments: eco_vec![
                            hir::CallArgument::Value(NodeId::from_index(1)),
                            hir::CallArgument::Variadic(eco_vec![NodeId::from_index(2)]),
                            hir::CallArgument::Default,
                        ],
                        evidence: eco_vec![],
                    },
                    source: None,
                },
            ],
            terminator: hir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });

    verify_hir(&program).unwrap();
}

#[test]
fn type_lowering_preserves_binder_and_nominal_identity() {
    let first_parameter = TypeParameterId::fresh();
    let second_parameter = TypeParameterId::fresh();
    let first_name = TypeName::new("Item");
    let second_name = TypeName::new("Item");
    let mut lowerer = TypeLowerer::new();

    let first_binder = lowerer.register_parameters([(first_parameter, "T".into())])[0];
    let second_binder = lowerer.register_parameters([(second_parameter, "T".into())])[0];
    assert_ne!(first_binder, second_binder);
    assert_eq!(
        lowerer
            .lower(&compose_types::Type::Param(first_parameter))
            .unwrap(),
        first_binder
    );

    let first_nominal = lowerer
        .lower(&compose_types::Type::App(first_name.clone(), vec![]))
        .unwrap();
    assert_eq!(
        lowerer
            .lower(&compose_types::Type::App(first_name, vec![]))
            .unwrap(),
        first_nominal
    );
    let second_nominal = lowerer
        .lower(&compose_types::Type::App(second_name, vec![]))
        .unwrap();
    assert_ne!(first_nominal, second_nominal);
}

#[test]
fn type_lowering_ignores_positional_labels_but_retains_named_slots() {
    let mut lowerer = TypeLowerer::new();
    let positional_named = compose_types::Type::Fn(
        vec![compose_typeinfo::FunctionParameter::new(
            Some("value".into()),
            compose_types::Type::Int,
        )],
        Box::new(compose_types::Type::Int),
    );
    let positional_anonymous = compose_types::Type::Fn(
        vec![compose_typeinfo::FunctionParameter::new(
            None,
            compose_types::Type::Int,
        )],
        Box::new(compose_types::Type::Int),
    );
    assert_eq!(
        lowerer.lower(&positional_named).unwrap(),
        lowerer.lower(&positional_anonymous).unwrap()
    );

    let first_named = compose_types::Type::Fn(
        vec![compose_typeinfo::FunctionParameter::optional(
            "first".into(),
            compose_types::Type::Int,
        )],
        Box::new(compose_types::Type::Int),
    );
    let second_named = compose_types::Type::Fn(
        vec![compose_typeinfo::FunctionParameter::optional(
            "second".into(),
            compose_types::Type::Int,
        )],
        Box::new(compose_types::Type::Int),
    );
    assert_ne!(
        lowerer.lower(&first_named).unwrap(),
        lowerer.lower(&second_named).unwrap()
    );
}

#[test]
fn checked_program_type_pass_consumes_declarations_and_body_facts() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "class Holder<T> { value: T } fn identity<T>(value: T) -> T { value } fn main() { let value = Holder { value: identity(1) }; }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));
    let input = compose_ir::emit::Input::new(&checked);

    let types = compose_ir::emit::type_table(&input).unwrap();
    assert!(types.iter().any(|(_, ty)| matches!(ty, TypeKind::Int)));
    assert!(
        types
            .iter()
            .any(|(_, ty)| matches!(ty, TypeKind::Parameter { .. }))
    );
    assert!(types.iter().any(|(_, ty)| matches!(
        ty,
        TypeKind::Nominal { name, .. } if name.contains("Holder")
    )));
}

#[test]
fn emits_checked_functions_locals_and_generic_direct_calls() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn identity<T>(value: T) -> T { value } fn main() { let value = identity(1); }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    let text = print::hir(&program).to_string();
    assert!(text.contains("root::identity"), "{text}");
    assert!(text.contains("root::main"), "{text}");
    assert!(text.contains("type_arguments"), "{text}");
    assert!(text.contains("Initialize"), "{text}");
}

#[test]
fn emits_source_defaults_and_variadic_call_slots() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn choose(first: Int, ...rest: Int, fallback: Int = 4) -> Int { first } fn main() { let value = choose(1, 2, 3); }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    let text = print::hir(&program).to_string();
    assert!(text.contains("Variadic"), "{text}");
    assert!(text.contains("Default"), "{text}");
    assert!(text.contains("Yield"), "{text}");
}

#[test]
fn emits_mutable_local_reassignment_as_a_store() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint("main.cmps", "fn main() { let mut value = 1; value = 2; }")
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    let text = print::hir(&program).to_string();
    assert!(text.contains("Initialize"), "{text}");
    assert!(text.contains("Store"), "{text}");
}

#[test]
fn emits_class_layout_order_field_reads_and_field_stores() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "class Pair<T> { value: T, label: String } fn main() { let pair = Pair { label: \"x\", value: 1 }; let value: Int = pair.value; pair.label = \"y\"; }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    assert_eq!(program.classes.len(), 1);
    assert_eq!(program.classes[0].fields[0].name, "value");
    assert_eq!(program.classes[0].fields[1].name, "label");

    let nodes = &program.functions[0].regions[0].nodes;
    let allocation = nodes
        .iter()
        .find_map(|node| match &node.kind {
            hir::NodeKind::AllocateClass { fields } => Some(fields),
            _ => None,
        })
        .expect("class allocation");
    assert!(matches!(
        nodes[allocation[0].index()].kind,
        hir::NodeKind::Int(1)
    ));
    assert!(matches!(
        &nodes[allocation[1].index()].kind,
        hir::NodeKind::String(value) if value == "x"
    ));
    assert!(nodes.iter().any(|node| matches!(
        node.kind,
        hir::NodeKind::Load(hir::Place::Field { field, .. })
            if field == compose_ir::FieldSlot::from_index(0)
    )));
    assert!(nodes.iter().any(|node| matches!(
        node.kind,
        hir::NodeKind::Store {
            place: hir::Place::Field { field, .. },
            ..
        } if field == compose_ir::FieldSlot::from_index(1)
    )));
}

#[test]
fn verifier_rejects_field_types_that_disagree_with_their_class_layout() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "class Item { value: Int } fn main() { let item = Item { value: 1 }; let value = item.value; }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));
    let mut program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    let boolean = program.types.intern(TypeKind::Bool);
    program.classes.make_mut()[0].fields.make_mut()[0].ty = boolean;

    let error = verify_hir(&program).unwrap_err();
    assert!(error.message.contains("allocation field"), "{error}");
}

#[test]
fn emits_language_core_primitives_as_typed_intrinsics() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn main() { let value = -(1 + 2) * 3 / 4 % 5; let flag = !false; let same = +value; }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    let text = print::hir(&program).to_string();
    for operation in ["IntAdd", "IntNeg", "IntMul", "IntDiv", "IntRem", "BoolNot"] {
        assert!(text.contains(operation), "missing {operation} in {text}");
    }
}

#[test]
fn verifier_rejects_intrinsics_with_the_wrong_operand_type() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    let boolean = program.types.intern(TypeKind::Bool);
    let int = program.types.intern(TypeKind::Int);
    program.functions.push(hir::Function {
        evidence_parameters: eco_vec![],
        name: "broken".into(),
        type_parameters: eco_vec![],
        locals: eco_vec![],
        parameters: eco_vec![],
        result: unit,
        entry: RegionId::from_index(0),
        regions: eco_vec![hir::Region {
            nodes: eco_vec![
                hir::Node {
                    ty: boolean,
                    kind: hir::NodeKind::Bool(true),
                    source: None,
                },
                hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Intrinsic {
                        operation: compose_ir::Intrinsic::IntNeg,
                        arguments: eco_vec![NodeId::from_index(0)],
                    },
                    source: None,
                },
            ],
            terminator: hir::Terminator::Return(None),
            source: None,
        }],
        source: None,
    });

    let error = verify_hir(&program).unwrap_err();
    assert!(error.message.contains("intrinsic operand"), "{error}");
}

#[test]
fn emits_conditionals_and_short_circuit_operands_as_owned_regions() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn probe() -> Bool { true } fn choose(flag: Bool) -> Int { if (flag) { 1 } else if (!flag) { 2 } else { 3 } } fn both(flag: Bool) -> Bool { flag && probe() || false } fn main() {}",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    let choose = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::choose"))
        .expect("choose function");
    assert_eq!(
        choose
            .regions
            .iter()
            .flat_map(|region| &region.nodes)
            .filter(|node| matches!(node.kind, hir::NodeKind::If { .. }))
            .count(),
        2
    );
    let both = program
        .functions
        .iter()
        .find(|function| function.name.ends_with("::both"))
        .expect("both function");
    assert_eq!(
        both.regions
            .iter()
            .flat_map(|region| &region.nodes)
            .filter(|node| matches!(node.kind, hir::NodeKind::If { .. }))
            .count(),
        2
    );
    assert!(both.regions.iter().any(|region| {
        region
            .nodes
            .iter()
            .any(|node| matches!(node.kind, hir::NodeKind::Call { .. }))
    }));
}

#[test]
fn emits_while_conditions_and_loop_control_as_structured_regions() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn main() { let mut running = true; while (running) { if (running) { running = false; continue; } else { break; } } }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    let function = &program.functions[0];
    assert!(function.regions.iter().any(|region| {
        region
            .nodes
            .iter()
            .any(|node| matches!(node.kind, hir::NodeKind::Loop { .. }))
    }));
    assert!(
        function
            .regions
            .iter()
            .any(|region| matches!(region.terminator, hir::Terminator::Break(None)))
    );
    assert!(
        function
            .regions
            .iter()
            .any(|region| matches!(region.terminator, hir::Terminator::Continue))
    );
}

#[test]
fn emits_lambdas_as_functions_with_typed_environment_wiring() {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint(
            "main.cmps",
            "fn main() { let offset = 1; let add: Fn(Int) -> Int = { value => value + offset }; let result: Int = add(2); }",
        )
        .build()
        .unwrap();
    let checked = compose_types::check_checked_program(&world, world.graph.clone())
        .unwrap()
        .unwrap_or_else(|invalid| panic!("{:?}", invalid.report().source_diagnostics()));

    let program = compose_ir::emit::emit(&compose_ir::emit::Input::new(&checked)).unwrap();
    verify_hir(&program).unwrap();
    assert_eq!(program.functions.len(), 2);
    let lambda = program
        .functions
        .iter()
        .find(|function| function.name.starts_with("lambda@"))
        .expect("lambda function");
    assert_eq!(lambda.parameters.len(), 1);
    let captures = program.functions[0]
        .regions
        .iter()
        .flat_map(|region| &region.nodes)
        .find_map(|node| match &node.kind {
            hir::NodeKind::Closure { captures, .. } if !captures.is_empty() => Some(captures),
            _ => None,
        })
        .expect("capturing closure");
    assert_eq!(captures.len(), 1);
    assert_eq!(captures[0].local.index(), 0);
}
