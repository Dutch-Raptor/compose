#![doc = include_str!("../README.md")]
pub mod coherence;
/// Strongly typed identities shared across compiler phases.
pub mod ids;
/// Nominal and source-backed names with explicit identity semantics.
pub mod intern;
/// Validated declaration construction and immutable lookup.
pub mod registry;
/// Phase-independent type expressions and declaration schemas.
pub mod semantic;
pub use ids::{
    AssociatedTypeId, EvidenceParameterSlot, FieldId, FieldSlot, FunctionId, FunctionParameterSlot,
    ImplementationId, InterfaceMethodSlot, SymbolId, TypeArgumentSlot, TypeParameterId,
    TypeParameterSlot,
};
pub use intern::{InterfaceName, Name, TypeName};
pub use registry::{
    DeclarationError, DeclarationErrorKind, DeclarationPath, RegisteredType, TypeInfoBuilder,
    TypeInfoRegistry,
};
pub use semantic::{
    CallableSignature, DefinitionKind, EvidenceFailure, EvidenceMode, FieldDefinition,
    FunctionParameter, FunctionSignature, GenericParameter, InterfaceImplementation,
    MethodDefinition, ParameterMode, Receiver, SymbolNames, TypeDefinition, TypeExpr, TypePath,
    VariantDefinition,
};
