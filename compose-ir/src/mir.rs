//! Monomorphic control-flow IR consumed by execution backends.

use crate::source_map::SourceMap;
use crate::{
    BlockId, ExternalInstanceId, MirFunctionId, PlaceId, SourceId, TypeId, TypeTable, ValueId,
    VtableId,
};
use serde::{Deserialize, Serialize};

/// Concrete program after reachability-driven monomorphisation.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct Program {
    /// Interned concrete semantic types.
    pub types: TypeTable,
    /// Diagnostic provenance independent of backend layout.
    pub sources: SourceMap,
    /// Reachable function instances in stable identity order.
    pub functions: Vec<Function>,
    /// Dynamic interface tables required by existential calls.
    pub vtables: Vec<Vtable>,
}

/// One concrete function control-flow graph.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Function {
    /// Human-readable specialized name.
    pub name: String,
    /// Parameter places in declaration-slot order.
    pub parameters: Vec<PlaceId>,
    /// Declared concrete result type.
    pub result: TypeId,
    /// Addressable storage in stable identity order.
    pub places: Vec<Place>,
    /// Entry block.
    pub entry: BlockId,
    /// Basic blocks in stable identity order.
    pub blocks: Vec<BasicBlock>,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

/// One addressable storage location whose physical layout is backend-defined.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Place {
    /// Optional name used by diagnostics and printers.
    pub name: Option<String>,
    /// Concrete semantic type stored at the place.
    pub ty: TypeId,
    /// Whether explicit stores may target this place.
    pub mutable: bool,
    /// Place derivation used by backends to compute an address.
    pub kind: PlaceKind,
}

/// Logical derivation of a place.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum PlaceKind {
    /// Function-owned local storage.
    Local,
    /// Field of an identity-bearing class value.
    Field { receiver: ValueId, field: u32 },
}

/// Straight-line operations ending in exactly one terminator.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct BasicBlock {
    /// Operations evaluated in order.
    pub operations: Vec<Operation>,
    /// Required control-flow edge or function exit.
    pub terminator: Terminator,
    /// Optional provenance for the block's structured origin.
    pub source: Option<SourceId>,
}

/// One concrete operation and its classified impact.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Operation {
    /// Semantic result type.
    pub ty: TypeId,
    /// Operation semantics.
    pub kind: OperationKind,
    /// Conservative impact classification for optimization and scheduling.
    pub impact: Impact,
    /// Optional authored provenance.
    pub source: Option<SourceId>,
}

/// Concrete operation semantics. An operation's [`ValueId`] is its position in
/// the containing function's block-order value numbering.
///
/// Value operands must name an earlier operation in the same block. A value
/// that remains live across a control-flow edge must be written to a [`Place`]
/// and loaded in the successor. This keeps the initial MIR independent of phi
/// nodes and gives every backend the same explicit storage contract.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum OperationKind {
    Unit,
    Bool(bool),
    Int(i64),
    String(String),
    Load(PlaceId),
    Initialize {
        place: PlaceId,
        value: ValueId,
    },
    Store {
        place: PlaceId,
        value: ValueId,
    },
    AllocateClass {
        ty: TypeId,
        fields: Vec<ValueId>,
    },
    Call {
        target: CallTarget,
        arguments: Vec<ValueId>,
    },
    Closure {
        function: MirFunctionId,
        captures: Vec<ValueId>,
    },
}

/// Concrete call form selected before backend lowering.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum CallTarget {
    Direct(MirFunctionId),
    External(ExternalInstanceId),
    Vtable { table: VtableId, slot: u32 },
}

/// Observable impact of an operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Impact {
    Pure,
    Allocation,
    Read,
    Write,
    External,
    Failing,
    Control,
}

/// Explicit end of one basic block.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Terminator {
    Goto(BlockId),
    Branch {
        condition: ValueId,
        then_block: BlockId,
        else_block: BlockId,
    },
    Return(Option<ValueId>),
    Unreachable,
}

/// Runtime dispatch table containing only an interface's dynamic surface.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Vtable {
    /// Applied existential interface identity.
    pub interface: TypeId,
    /// Concrete payload semantic type.
    pub payload: TypeId,
    /// Function instances in interface slot order.
    pub methods: Vec<MirFunctionId>,
    /// Optional diagnostic provenance of the selected implementation.
    pub source: Option<SourceId>,
}
