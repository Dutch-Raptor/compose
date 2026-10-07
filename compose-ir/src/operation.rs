//! Primitive operations whose semantics belong to the Compose language core.

use serde::{Deserialize, Serialize};

/// Closed set of backend-independent primitive operations.
///
/// Intrinsics are used only for semantics guaranteed by the compiler. Library
/// behavior remains an ordinary call, including interface-based equality.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum Intrinsic {
    /// Arithmetic negation of one integer.
    IntNeg,
    /// Addition of two integers.
    IntAdd,
    /// Subtraction of two integers.
    IntSub,
    /// Multiplication of two integers.
    IntMul,
    /// Integer division, which fails when the divisor is zero.
    IntDiv,
    /// Integer remainder, which fails when the divisor is zero.
    IntRem,
    /// Logical negation of one boolean.
    BoolNot,
}

impl Intrinsic {
    /// Returns the exact number of operands required by this operation.
    #[must_use]
    pub const fn arity(self) -> usize {
        match self {
            Self::IntNeg | Self::BoolNot => 1,
            Self::IntAdd | Self::IntSub | Self::IntMul | Self::IntDiv | Self::IntRem => 2,
        }
    }

    /// Returns whether execution may fail for valid operands.
    #[must_use]
    pub const fn may_fail(self) -> bool {
        matches!(self, Self::IntDiv | Self::IntRem)
    }
}
