//! Iterator state for integer and character ranges.

use crate::diag::SourceResult;
use compose_library::diag::{StrResult, bail};
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::iterator::ValueIterator;
use compose_library::foundations::types::{Range, Str};
use compose_library::{Value, Vm};
use ecow::eco_format;
use std::sync::{Arc, Mutex};

#[derive(Debug, Clone, PartialEq)]
enum RangeIterType {
    Int(i64),
    Char(u32),
    Exhausted,
}

impl RangeIterType {
    fn nth(&mut self, n: usize) -> Option<RangeIterType> {
        let next = n.checked_add(1);
        let (item, successor) = match *self {
            Self::Int(current) => {
                let item = i64::try_from(n)
                    .ok()
                    .and_then(|offset| current.checked_add(offset))
                    .map(Self::Int);
                let successor = next
                    .and_then(|offset| i64::try_from(offset).ok())
                    .and_then(|offset| current.checked_add(offset))
                    .map(Self::Int);
                (item, successor)
            }
            Self::Char(current) => (
                advance_scalar(current, n).map(Self::Char),
                next.and_then(|offset| advance_scalar(current, offset))
                    .map(Self::Char),
            ),
            Self::Exhausted => return None,
        };
        *self = successor.unwrap_or(Self::Exhausted);
        item
    }
}

fn advance_scalar(current: u32, offset: usize) -> Option<u32> {
    let offset = u32::try_from(offset).ok()?;
    let mut advanced = current.checked_add(offset)?;
    if current < 0xD800 && advanced >= 0xD800 {
        advanced = advanced.checked_add(0x800)?;
    }
    char::from_u32(advanced).map(u32::from)
}

impl IntoValue for RangeIterType {
    fn into_value(self) -> Value {
        match self {
            RangeIterType::Int(c) => Value::Int(c),
            RangeIterType::Char(c) => Value::Str(Str::from(eco_format!(
                "{}",
                char::from_u32(c).expect("Invalid char code. This is a bug.")
            ))),
            RangeIterType::Exhausted => unreachable!("exhausted ranges do not yield values"),
        }
    }
}

#[derive(Debug, Clone)]
pub struct RangeIter {
    current: Arc<Mutex<RangeIterType>>,
    max_inclusive: bool,
    max: Option<RangeIterType>,
}

impl PartialEq for RangeIter {
    fn eq(&self, other: &Self) -> bool {
        if self.max_inclusive != other.max_inclusive {
            return false;
        }
        if self.max != other.max {
            return false;
        }

        super::shared_state_eq(&self.current, &other.current)
    }
}

impl RangeIter {
    pub fn new(range: &Range) -> StrResult<Self> {
        let (cur, max, inclusive) = match range {
            Range::Int(r) => (
                r.start.map(RangeIterType::Int),
                r.end.map(RangeIterType::Int),
                r.include_end,
            ),
            Range::Char(r) => (
                r.start.map(|char| RangeIterType::Char(char as u32)),
                r.end.map(|char| RangeIterType::Char(char as u32)),
                r.include_end,
            ),
        };

        let Some(cur) = cur else {
            bail!("Range iterator must have a start value.");
        };

        Ok(Self {
            current: Arc::new(Mutex::new(cur)),
            max_inclusive: inclusive,
            max,
        })
    }
}

impl ValueIterator for RangeIter {
    fn next(&self, vm: &mut dyn Vm) -> SourceResult<Option<Value>> {
        self.nth(vm, 0)
    }

    fn nth(&self, _: &mut dyn Vm<'_>, n: usize) -> SourceResult<Option<Value>> {
        let mut current = self
            .current
            .lock()
            .expect("range iterator state lock poisoned");
        let Some(next) = current.nth(n) else {
            return Ok(None);
        };

        let Some(max) = &self.max else {
            return Ok(Some(next.into_value()));
        };

        let max_ok = match (&next, max) {
            (RangeIterType::Char(c), RangeIterType::Char(m)) => {
                if self.max_inclusive {
                    c <= m
                } else {
                    c < m
                }
            }
            (RangeIterType::Int(c), RangeIterType::Int(m)) => {
                if self.max_inclusive {
                    c <= m
                } else {
                    c < m
                }
            }
            _ => unreachable!("Invalid range iterator state. This is a bug."),
        };

        if !max_ok {
            return Ok(None);
        }

        Ok(Some(next.into_value()))
    }
}

#[cfg(test)]
mod tests {
    use super::{RangeIterType, advance_scalar};

    #[test]
    fn nth_returns_the_selected_item_and_advances_past_it() {
        let mut integers = RangeIterType::Int(10);
        assert_eq!(integers.nth(2), Some(RangeIterType::Int(12)));
        assert_eq!(integers.nth(0), Some(RangeIterType::Int(13)));

        let mut characters = RangeIterType::Char(u32::from('a'));
        assert_eq!(characters.nth(1), Some(RangeIterType::Char(u32::from('b'))));
        assert_eq!(characters.nth(0), Some(RangeIterType::Char(u32::from('c'))));
    }

    #[test]
    fn scalar_advancement_skips_surrogates_and_stops_after_unicode() {
        assert_eq!(advance_scalar(0xD7FF, 1), Some(0xE000));
        assert_eq!(advance_scalar(0x10_FFFF, 1), None);
    }

    #[test]
    fn integer_advancement_exhausts_instead_of_wrapping() {
        let mut integers = RangeIterType::Int(i64::MAX);
        assert_eq!(integers.nth(0), Some(RangeIterType::Int(i64::MAX)));
        assert_eq!(integers.nth(0), None);
    }
}
