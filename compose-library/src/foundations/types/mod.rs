//! Rust representations of the built-in Compose value types.
//!
//! Use [`NativeType`] and the registration macros when adding a Rust-backed type.
//! Collection and reference-like values retain heap handles; primitive wrappers
//! convert directly through [`crate::foundations::cast`].

pub mod bool;
pub mod boxed;
pub mod class;
pub mod func;
pub mod int;
pub mod map;
pub mod range;
pub mod str;
pub mod ty;
pub mod unit;
pub mod vector;

pub use crate::foundations::module::Module;
pub use boxed::Boxed;
pub use class::ClassValue;
pub use func::Func;
pub use map::{Map, MapValue};
pub use range::{Range, RangeImpl, RangeValue};
pub use str::Str;
pub use ty::{NativeType, NativeTypeData, Type};
pub use unit::UnitValue;
pub use vector::{VecValue, Vector};
