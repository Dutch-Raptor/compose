//! Shared semantic vocabulary for resolution, checking, libraries, and runtimes.
//!
//! This lowest semantic layer defines stable declaration identities, nominal
//! names, phase-parameterized type expressions, callable/type declarations, and
//! validated registries. It depends on neither syntax nor runtime values. A
//! consumer selects the variable and error payloads appropriate to its phase;
//! nominal equality always follows identity rather than spelling.
pub mod coherence;
/// Strongly typed identities shared across compiler phases.
pub mod ids;
/// Nominal and source-backed names with explicit identity semantics.
pub mod intern;
/// Validated declaration construction and immutable lookup.
pub mod registry;
/// Phase-independent type expressions and declaration schemas.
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
