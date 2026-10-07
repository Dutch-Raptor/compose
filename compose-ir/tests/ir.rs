use compose_ir::hir;
use compose_ir::mir;
use compose_ir::print;
use compose_ir::verify::{verify_hir, verify_mir};
use compose_ir::{BlockId, LocalId, NodeId, PlaceId, RegionId, TypeKind, ValueId};

#[test]
fn verifies_and_prints_minimal_hir() {
    let mut program = hir::Program::default();
    let unit = program.types.intern(TypeKind::Unit);
    program.functions.push(hir::Function {
        name: "root::main".into(),
        type_parameters: vec![],
        locals: vec![],
        parameters: vec![],
        result: unit,
        entry: RegionId::from_index(0).unwrap(),
        regions: vec![hir::Region {
            nodes: vec![],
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
        name: "broken".into(),
        type_parameters: vec![],
        locals: vec![],
        parameters: vec![],
        result: unit,
        entry: RegionId::from_index(1).unwrap(),
        regions: vec![],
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
        parameters: vec![],
        result: unit,
        places: vec![],
        entry: BlockId::from_index(0).unwrap(),
        blocks: vec![mir::BasicBlock {
            operations: vec![],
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
        parameters: vec![],
        result: unit,
        places: vec![],
        entry: BlockId::from_index(1).unwrap(),
        blocks: vec![],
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
        name: "broken".into(),
        type_parameters: vec![],
        locals: vec![hir::Local {
            name: Some("value".into()),
            ty: int,
            mutable: false,
            source: None,
        }],
        parameters: vec![],
        result: unit,
        entry: RegionId::from_index(0).unwrap(),
        regions: vec![hir::Region {
            nodes: vec![
                hir::Node {
                    ty: int,
                    kind: hir::NodeKind::Int(1),
                    source: None,
                },
                hir::Node {
                    ty: unit,
                    kind: hir::NodeKind::Store {
                        place: hir::Place::Local(LocalId::from_index(0).unwrap()),
                        value: NodeId::from_index(0).unwrap(),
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
        parameters: vec![],
        result: unit,
        places: vec![mir::Place {
            name: Some("value".into()),
            ty: int,
            mutable: false,
            kind: mir::PlaceKind::Local,
        }],
        entry: BlockId::from_index(0).unwrap(),
        blocks: vec![mir::BasicBlock {
            operations: vec![
                mir::Operation {
                    ty: int,
                    kind: mir::OperationKind::Int(1),
                    impact: mir::Impact::Pure,
                    source: None,
                },
                mir::Operation {
                    ty: unit,
                    kind: mir::OperationKind::Store {
                        place: PlaceId::from_index(0).unwrap(),
                        value: ValueId::from_index(0).unwrap(),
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
        name: "broken".into(),
        type_parameters: vec![],
        locals: vec![],
        parameters: vec![],
        result: unit,
        entry: RegionId::from_index(0).unwrap(),
        regions: vec![hir::Region {
            nodes: vec![hir::Node {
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
        parameters: vec![],
        result: unit,
        places: vec![],
        entry: BlockId::from_index(0).unwrap(),
        blocks: vec![
            mir::BasicBlock {
                operations: vec![mir::Operation {
                    ty: boolean,
                    kind: mir::OperationKind::Bool(true),
                    impact: mir::Impact::Pure,
                    source: None,
                }],
                terminator: mir::Terminator::Goto(BlockId::from_index(1).unwrap()),
                source: None,
            },
            mir::BasicBlock {
                operations: vec![],
                terminator: mir::Terminator::Branch {
                    condition: ValueId::from_index(0).unwrap(),
                    then_block: BlockId::from_index(2).unwrap(),
                    else_block: BlockId::from_index(2).unwrap(),
                },
                source: None,
            },
            mir::BasicBlock {
                operations: vec![],
                terminator: mir::Terminator::Return(None),
                source: None,
            },
        ],
        source: None,
    });

    let error = verify_mir(&program).unwrap_err();
    assert!(error.message.contains("in this block"), "{error}");
}
