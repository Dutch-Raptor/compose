//! Structured generic IR emitted directly from valid static-analysis output.
//!
//! Calls retain proofs in callable-bound order. Interface calls name a complete
//! method slot; its receiver requirement selects an override, default body, or
//! native adapter through the implementation catalog. Dynamic proofs preserve an
//! applied interface's dispatch capability, while each packed receiver carries
//! its own witness. Use [`crate::emit`] to construct HIR from checked programs and
//! [`crate::verify::verify_hir`] to validate deserialized or transformed programs.

use crate::source_map::SourceMap;
use crate::{
    EvidenceParameterSlot, ExternalDeclarationId, FieldSlot, HirFunctionId, ImplementationId,
    InterfaceMethodSlot, LocalId, NodeId, RegionId, SourceId, TypeId, TypeTable, VtableSlot,
};
use ecow::{EcoString, EcoVec};
use serde::{Deserialize, Serialize};

/// A generic program whose declaration and body identities are program-local.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
pub struct Program {
    /// Interned semantic types referenced by every function.
    pub types: TypeTable,
    /// Diagnostic provenance, independent of semantic identity.
    pub sources: SourceMap,
    /// Source class layouts indexed by their nominal declaration identity.
    pub classes: EcoVec<ClassLayout>,
    /// Functions in stable identity order.
    pub functions: EcoVec<Function>,
    /// Runtime declarations in external identity order, retained for linkage and verification.
    pub externals: EcoVec<ExternalDeclaration>,
    /// Coherent implementation contracts in checked implementation identity order.
    pub implementations: EcoVec<Implementation>,
    /// Declaring binder groups; callables may inherit these without owning them.
    pub binders: EcoVec<BinderDeclaration>,
    /// Interface application and dynamic-slot contracts.
    pub interfaces: EcoVec<InterfaceDeclaration>,
}

/// One declaration's own ordered generic binders, excluding inherited binders.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct BinderDeclaration {
    /// Parameter types with one declaring owner and consecutive positions.
    pub parameters: EcoVec<TypeId>,
}

/// Application binders and callable contracts for one interface's dynamic slots.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct InterfaceDeclaration {
    /// Interface type applied to its authored binders.
    pub ty: TypeId,
    /// Application binders in declaration order.
    pub type_parameters: EcoVec<TypeId>,
    /// Dynamic slot signatures with an erased, interface-typed receiver.
    pub methods: EcoVec<TypeId>,
    /// Complete method contracts, including concrete-only and associated members.
    pub callables: EcoVec<InterfaceMethod>,
}

/// One method's generic call contract and implementation-selection slot.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct InterfaceMethod {
    /// Authored name used to link native implementations.
    pub name: EcoString,
    /// Callable type before applying call-site substitutions.
    pub signature: TypeId,
    /// Callable binders, including the interface's receiver binder.
    pub type_parameters: EcoVec<TypeId>,
    /// Callable requirements in declaration order.
    pub evidence_parameters: EcoVec<EvidenceRequirement>,
    /// Requirement supplying the receiver's implementation witness.
    pub witness: EvidenceParameterSlot,
    /// Dynamic table position, absent for concrete-only and associated methods.
    pub vtable_slot: Option<VtableSlot>,
    /// Source default body used when an implementation has no override.
    pub default: Option<HirFunctionId>,
}

/// Portable linkage contract for one runtime-provided callable.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ExternalDeclaration {
    /// Library declaration name used to link the runtime implementation.
    pub name: EcoString,
    /// Generic callable type before applying call-site substitutions.
    pub signature: TypeId,
    /// Binders in declaration order.
    pub type_parameters: EcoVec<TypeId>,
    /// Required witnesses in declaration order.
    pub evidence_parameters: EcoVec<EvidenceRequirement>,
}

/// The relationship guaranteed by one declared witness slot.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct EvidenceRequirement {
    /// Type that provides the witness.
    pub target: TypeId,
    /// Applied interface provided by the witness.
    pub interface: TypeId,
    /// Whether the witness grants concrete rather than only dynamic dispatch.
    pub concrete: bool,
}

/// A coherent implementation template and the witnesses needed to construct it.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Implementation {
    /// Implementation binders in substitution order.
    pub type_parameters: EcoVec<TypeId>,
    /// Target and applied interface proven by this implementation.
    pub provides: EvidenceRequirement,
    /// Nested witness contracts in declaration order.
    pub requirements: EcoVec<EvidenceRequirement>,
    /// Method bodies in the provided interface's complete callable-slot order.
    pub methods: EcoVec<MethodBody>,
}

/// Body selected for one coherent implementation's method.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum MethodBody {
    /// Source override whose own generic contract supplies its parameter order.
    Function {
        /// Source function implementing this method.
        function: HirFunctionId,
        /// Body substitutions expressed in implementation and interface-method binders.
        type_arguments: EcoVec<TypeId>,
        /// Sources for the body's required witnesses, in body-bound order.
        evidence_arguments: EcoVec<MethodEvidenceSource>,
        /// Interface-call argument slots in the source body's parameter order.
        argument_slots: EcoVec<crate::FunctionParameterSlot>,
    },
    /// The interface declaration's default body.
    Default,
    /// Runtime adapter linked by the implementation relationship and method name.
    Native,
}

/// Origin of a source override's witness argument.
#[derive(Clone, Copy, Debug, Serialize, Deserialize)]
pub enum MethodEvidenceSource {
    /// Nested requirement of the selected implementation witness.
    Implementation(EvidenceParameterSlot),
    /// Requirement supplied to the interface method call.
    Call(EvidenceParameterSlot),
}

/// Generic logical storage layout for one source class.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ClassLayout {
    /// Nominal class type applied to its declaration binders.
    pub ty: TypeId,
    /// Declaration binders in source order.
    pub type_parameters: EcoVec<TypeId>,
    /// Fields in logical slot order.
    pub fields: EcoVec<ClassField>,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

/// One field in a class's logical storage layout.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ClassField {
    /// Authored name retained for diagnostics and textual IR.
    pub name: EcoString,
    /// Field type expressed in the class's generic binders.
    pub ty: TypeId,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

/// One generic function with structured owned regions.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Function {
    /// Human-readable qualified name.
    pub name: EcoString,
    /// Generic binders in declaration order.
    pub type_parameters: EcoVec<TypeId>,
    /// Witness slots available to this function's body in declaration order.
    pub evidence_parameters: EcoVec<EvidenceRequirement>,
    /// Locals in stable identity order, including parameters and captures.
    pub locals: EcoVec<Local>,
    /// Parameters in normalized declaration-slot order.
    pub parameters: EcoVec<Parameter>,
    /// Declared result type.
    pub result: TypeId,
    /// Function entry region.
    pub entry: RegionId,
    /// Structured regions owned exclusively by this function.
    pub regions: EcoVec<Region>,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

/// One generic callable parameter and its callable-owned default.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Parameter {
    /// Optional authored name retained by callable type identity where required.
    pub name: Option<EcoString>,
    /// Local initialized before the function body begins.
    pub local: LocalId,
    /// Type accepted by this call slot; variadics accept zero or more values of this type.
    pub ty: TypeId,
    /// Argument-matching behavior of the slot.
    pub mode: crate::ParameterMode,
    /// Region evaluated per omitted call, after all explicit arguments.
    pub default: Option<RegionId>,
}

/// One addressable local place.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Local {
    /// Optional authored name used by diagnostics and printers.
    pub name: Option<EcoString>,
    /// Semantic type stored in the place.
    pub ty: TypeId,
    /// Whether the local binding may be assigned after initialization.
    pub mutable: bool,
    /// Optional declaration provenance.
    pub source: Option<SourceId>,
}

/// Structured sequence ending in exactly one explicit control transfer.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Region {
    /// Nodes evaluated in source-defined order.
    pub nodes: EcoVec<Node>,
    /// Control transfer required at the end of the region.
    pub terminator: Terminator,
    /// Optional provenance for the containing expression or block.
    pub source: Option<SourceId>,
}

/// One typed HIR operation.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Node {
    /// Semantic result type.
    pub ty: TypeId,
    /// Operation semantics.
    pub kind: NodeKind,
    /// Optional authored provenance.
    pub source: Option<SourceId>,
}

/// Structured HIR operations. Every operand is a prior node in the same region
/// unless the variant explicitly names a child region.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum NodeKind {
    /// Unit literal.
    Unit,
    /// Boolean literal.
    Bool(bool),
    /// Integer literal.
    Int(i64),
    /// String literal.
    String(EcoString),
    /// Reads the current value of a place.
    Load(Place),
    /// Marks a local's initialization and yields Unit.
    Initialize { local: LocalId, value: NodeId },
    /// Updates a place and yields Unit.
    Store { place: Place, value: NodeId },
    /// Allocates an identity-bearing class value from fields in layout order.
    AllocateClass { fields: EcoVec<NodeId> },
    /// Applies a language-core primitive to prior values.
    Intrinsic {
        operation: crate::Intrinsic,
        arguments: EcoVec<NodeId>,
    },
    /// Calls a normalized target with one operand per declared slot.
    Call {
        target: CallTarget,
        /// Instantiated generic arguments in declaration-binder order.
        type_arguments: EcoVec<TypeId>,
        arguments: EcoVec<CallArgument>,
        evidence: EcoVec<EvidencePlan>,
    },
    /// Packs a producer and its checked witness into the node's applied interface type.
    PackInterface {
        value: NodeId,
        evidence: EvidencePlan,
    },
    /// Evaluates exactly one branch and yields its region result.
    If {
        condition: NodeId,
        then_region: RegionId,
        else_region: RegionId,
    },
    /// Repeats a body region until its explicit terminator exits the loop.
    Loop { body: RegionId },
    /// Creates a closure from a generic function and typed captured values.
    Closure {
        function: HirFunctionId,
        captures: EcoVec<ClosureCapture>,
    },
}

/// Initialization of one closure-local environment slot.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ClosureCapture {
    /// Local read by the closure body.
    pub local: LocalId,
    /// Enclosing value copied into the closure environment.
    pub value: NodeId,
}

/// Addressable storage distinguished from computed values.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Place {
    /// Function-local storage.
    Local(LocalId),
    /// Mutable class field reached through an identity-bearing receiver value.
    Field {
        receiver: NodeId,
        field: FieldSlot,
        ty: TypeId,
    },
}

/// Callable selected entirely by static analysis.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum CallTarget {
    /// Compose function whose concrete instance is selected during monomorphisation.
    Function(HirFunctionId),
    /// Runtime-provided function declaration.
    External { declaration: ExternalDeclarationId },
    /// First-class callable value carrying code and any captured environment.
    Indirect(NodeId),
    /// Interface method selected using its receiver witness in the call's evidence.
    Interface {
        /// Applied interface proven by the selected receiver witness.
        interface: TypeId,
        /// Position in the interface's complete callable declaration surface.
        slot: InterfaceMethodSlot,
    },
    /// Method slot selected from an existential interface value.
    Vtable {
        interface: TypeId,
        slot: VtableSlot,
        signature: TypeId,
    },
}

/// One normalized call slot in the callee type's parameter order.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum CallArgument {
    /// Explicit value for a positional or optional-named slot.
    Value(NodeId),
    /// Explicit values collected by a variadic slot, in source order.
    Variadic(EcoVec<NodeId>),
    /// Omitted optional slot whose callable-owned default must run.
    Default,
}

/// Complete implementation evidence exported by static analysis.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum EvidencePlan {
    /// Statically selected coherent implementation and its nested requirements.
    Static {
        implementation: ImplementationId,
        /// Instantiated types in the implementation's binder order.
        type_arguments: EcoVec<TypeId>,
        arguments: EcoVec<Self>,
    },
    /// Witness supplied by a generic declaration's bound slot.
    Parameter {
        index: EvidenceParameterSlot,
        target: TypeId,
        interface: TypeId,
    },
    /// Erased dispatch capability for an applied interface; each receiver carries its own table.
    Dynamic { interface: TypeId },
}

/// Explicit completion of a structured region.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub enum Terminator {
    /// Supplies the region's value to its owning structured operation.
    Yield(NodeId),
    /// Returns from the containing function.
    Return(Option<NodeId>),
    /// Exits the nearest loop, optionally with a value.
    Break(Option<NodeId>),
    /// Starts the nearest loop's next iteration.
    Continue,
    /// Marks a statically unreachable endpoint.
    Unreachable,
}
