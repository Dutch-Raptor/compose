#![doc = include_str!("../README.md")]
mod diagnostics;
mod facts;
#[cfg(feature = "fixture")]
pub mod fixture;
mod model;
mod solver;
mod storage;

pub use diagnostics::Diagnostics;
pub use facts::{
    GenericBinder, GenericOwnerId, InterfaceLayout, NormalizedArgument, NormalizedCall,
    PlaceCapability, TypedCapture,
};
pub use model::{
    AnnotationSite, AnnotationSuggestion, Argument, Branch, CallArgumentSlot, CallSite,
    CallableKind, Completion, ConditionalBranchSlot, DiagnosticKind, DiagnosticPayload,
    InferenceEvidence, InferenceSubject, Origin, OriginKind, Outcome, Signature, Ty, Type,
    TypeDiagnostic, TypePath, TypeRequirement, Unknown,
};
pub use solver::{CheckedCoercion, CheckedEvidence, EvidenceSource, TypeResolver, TypingResult};
pub use storage::{DiagnosticId, TyVarId};

mod body;
mod check;
mod checked;
mod declared;
pub use check::{
    CheckDiagnostic, ClassFieldLayout, ClassLayout, FieldInfo, FileCheckResult, FileDeclarations,
    FileDiagnostics, FileExpressions, FileSource, FunctionInfo, Member, check_file, check_program,
};
pub use checked::{
    CheckedCall, CheckedCallTarget, CheckedProgram, InvalidProgram, check_checked_program,
};
pub use declared::{DeclaredSignature, DeclaredType};
