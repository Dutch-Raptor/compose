//! Native mapping and standard methods for Compose integers.

use compose_library::Value;
use compose_library::diag::StrResult;
use compose_macros::{cast, func};
use compose_macros::{scope, ty};

#[ty(scope, cast, name = "int")]
type i64;

#[scope]
impl i64 {
    #[func]
    pub fn increment(value: i64) -> i64 {
        value + 1
    }

    #[func]
    pub fn incremented(self) -> i64 {
        self + 1
    }

    #[func]
    pub fn add(self, other: i64) -> i64 {
        self + other
    }

    #[func(name = "pow")]
    pub fn power(self, exponent: i64) -> StrResult<i64> {
        let exponent = u32::try_from(exponent)
            .map_err(|_| format!("exponent must be between 0 and {}", u32::MAX))?;
        Ok(self.pow(exponent))
    }
}

cast! {
    usize,
    self => Value::Int(self as i64),
    v: i64 => v as usize,
}
