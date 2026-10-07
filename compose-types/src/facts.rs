//! Normalized body facts consumed by lowering and editor adapters.
//!
//! These facts describe semantic decisions made while walking syntax but do not
//! belong to type equality solving. They use resolver identities so consumers
//! can join them with types, symbols, and source spans without repeating those
//! decisions.

use compose_resolve::ExprId;
use compose_typeinfo::SymbolId;

/// A call's arguments arranged in declared parameter-slot order.
///
/// Explicit expressions retain their source identities so lowering can evaluate
/// them in source order before assembling the call. Every declared slot occurs
/// exactly once, including empty variadics and omitted defaults.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NormalizedCall {
    /// Arguments in the callee type's parameter order.
    pub arguments: Vec<NormalizedArgument>,
}

/// The value source selected for one normalized parameter slot.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NormalizedArgument {
    /// One explicitly supplied expression.
    Explicit(ExprId),
    /// Explicit expressions collected by a variadic parameter, in source order.
    Variadic(Vec<ExprId>),
    /// An omitted optional slot whose callable-owned default runs for this call.
    Default,
}

/// Addressability guaranteed for a checked expression.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PlaceCapability {
    /// The expression denotes storage that may be read but not reassigned.
    ReadOnly,
    /// The expression denotes storage that may be read and reassigned.
    Mutable,
}

/// One closure environment slot selected by name resolution and finalized by typing.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedCapture {
    /// Synthetic binding used by references inside the closure.
    pub binding: SymbolId,
    /// Enclosing binding whose value initializes this environment slot.
    pub source: SymbolId,
    /// Final semantic type stored in the slot.
    pub ty: crate::Type,
}
