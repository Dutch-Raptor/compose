//! Runtime-independent nominal declarations and phase-parameterized type expressions.
pub mod coherence;
pub mod ids;
pub mod intern;
pub mod registry;
pub mod semantic;
pub use ids::{FieldId, FunctionId, SymbolId, TypeParameterId};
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
