//! Monomorphic control-flow IR consumed by execution backends.

use crate::source_map::SourceMap;
use crate::{
    BlockId, ExternalInstanceId, FieldSlot, MirFunctionId, PlaceId, SourceId, TypeId, TypeTable,
    ValueId, VtableId, VtableSlot,
};
use ecow::{EcoString, EcoVec};
use serde::{Deserialize, Serialize};

/// Concrete program after reachability-driven monomorphisation.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct Program {
    /// Interned concrete semantic types.
    pub types: TypeTable,
    /// Diagnostic provenance independent of backend layout.
    pub sources: SourceMap,
    /// Reachable function instances in stable identity order.
    pub functions: EcoVec<Function>,
    /// Dynamic interface tables required by existential calls.
    pub vtables: EcoVec<Vtable>,
}

/// One concrete function control-flow graph.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Function {
    /// Human-readable specialized name.
    pub name: EcoString,
    /// Parameters in declaration-slot order.
    pub parameters: EcoVec<Parameter>,
    /// Declared concrete result type.
    pub result: TypeId,
    /// Addressable storage in stable identity order.
    pub places: EcoVec<Place>,
    /// Entry block.
    pub entry: BlockId,
    /// Basic blocks in stable identity order.
    pub blocks: EcoVec<BasicBlock>,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

impl Function {
    /// Returns every function-local value identity in block and operation order.
    #[must_use]
    pub fn value_ids(&self) -> impl ExactSizeIterator<Item = ValueId> {
        let count = self
            .blocks
            .iter()
            .map(|block| block.operations.len())
            .sum::<usize>();
        (0..count).map(ValueId::from_index)
    }
}

/// One concrete callable parameter and its lowered default thunk.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Parameter {
    /// Optional authored name retained by callable type identity where required.
    pub name: Option<EcoString>,
    /// Place initialized before the function body begins.
    pub place: PlaceId,
    /// Concrete type accepted by this call slot.
    pub ty: TypeId,
    /// Argument-matching behavior of the slot.
    pub mode: crate::ParameterMode,
    /// Function evaluated for an omitted optional slot using the callable environment.
    pub default: Option<MirFunctionId>,
}

/// One addressable storage location whose physical layout is backend-defined.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Place {
    /// Optional name used by diagnostics and printers.
    pub name: Option<EcoString>,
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
    Field { receiver: ValueId, field: FieldSlot },
}

/// Straight-line operations ending in exactly one terminator.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct BasicBlock {
    /// Operations evaluated in order.
    pub operations: EcoVec<Operation>,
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
    String(EcoString),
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
        fields: EcoVec<ValueId>,
    },
    Intrinsic {
        operation: crate::Intrinsic,
        arguments: EcoVec<ValueId>,
    },
    Call {
        target: CallTarget,
        arguments: EcoVec<CallArgument>,
    },
    Closure {
        function: MirFunctionId,
        captures: EcoVec<ValueId>,
    },
}

/// Concrete call form selected before backend lowering.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum CallTarget {
    Direct(MirFunctionId),
    External {
        instance: ExternalInstanceId,
        signature: TypeId,
    },
    Indirect(ValueId),
    Vtable {
        table: VtableId,
        slot: VtableSlot,
        signature: TypeId,
    },
}

/// One normalized concrete call slot in parameter order.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum CallArgument {
    /// Explicit value for a positional or optional-named slot.
    Value(ValueId),
    /// Explicit values collected by a variadic slot, in source order.
    Variadic(EcoVec<ValueId>),
    /// Omitted optional slot whose callable-owned default must run.
    Default,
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
    pub methods: EcoVec<MirFunctionId>,
    /// Optional diagnostic provenance of the selected implementation.
    pub source: Option<SourceId>,
}
