//! Typed intermediate representations shared by Compose execution backends.
//!
//! [`hir`] preserves structured generic program semantics and explicit evidence.
//! [`mir`] represents concrete function instances as control-flow graphs. Both
//! forms use [`TypeTable`] for semantic types and [`source_map::SourceMap`] only
//! for diagnostic provenance. Run [`verify::verify_hir`] or
//! [`verify::verify_mir`] whenever an adapter constructs or transforms IR.

mod ids;
mod operation;
mod types;

pub mod emit;
pub mod hir;
pub mod mir;
pub mod monomorphise;
pub mod print;
pub mod source_map;
pub mod verify;

pub use compose_typeinfo::{
    EvidenceParameterSlot, FieldSlot, FunctionParameterSlot, ImplementationId, InterfaceMethodSlot,
};
pub use ids::*;
pub use operation::Intrinsic;
pub use types::{FunctionParameter, ParameterMode, TypeKind, TypeTable};
