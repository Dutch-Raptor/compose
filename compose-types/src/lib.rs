#![doc = include_str!("../README.md")]
mod diagnostics;
mod model;
mod solver;
mod storage;

pub use diagnostics::Diagnostics;
pub use model::{
    Argument, Branch, Completion, DiagnosticKind, DiagnosticPayload, Origin, OriginKind, Outcome,
    Signature, Ty, Type, TypeDiagnostic, TypePath, Unknown,
};
pub use solver::{TypeResolver, TypingResult};
pub use storage::{DiagnosticId, TyVarId};
