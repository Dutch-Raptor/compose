//! Character iteration over Compose strings.

use compose_library::Value;
use compose_library::diag::SourceResult;
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::iterator::ValueIterator;
use compose_library::vm::Vm;
use ecow::EcoString;
use std::sync::{Arc, Mutex};

#[derive(Debug, Clone)]
pub struct StringIterator {
    s: EcoString,
    byte_pos: Arc<Mutex<usize>>,
}

impl PartialEq for StringIterator {
    fn eq(&self, other: &Self) -> bool {
        if self.s != other.s {
            return false;
        }

        super::shared_state_eq(&self.byte_pos, &other.byte_pos)
    }
}

impl StringIterator {
    pub fn new(s: EcoString) -> Self {
        Self {
            s,
            byte_pos: Arc::new(Mutex::new(0)),
        }
    }
}

impl ValueIterator for StringIterator {
    fn next(&self, _: &mut dyn Vm) -> SourceResult<Option<Value>> {
        let mut idx = self
            .byte_pos
            .lock()
            .expect("string iterator state lock poisoned");

        if *idx >= self.s.len() {
            return Ok(None);
        }

        let Some(c) = self.s[*idx..].chars().next() else {
            return Ok(None);
        };

        *idx += c.len_utf8();

        Ok(Some(c.into_value()))
    }
}
