//! User-facing representations of runtime values.
//!
//! Implement [`Repr`] when a native value needs access to the VM while producing
//! its Compose representation. [`separated_list`] formats human-readable lists
//! used by composite values.

use compose_library::Vm;
use ecow::EcoString;

pub fn separated_list(pieces: &[impl AsRef<str>], last: &str) -> String {
    let mut buf = String::new();
    for (i, part) in pieces.iter().enumerate() {
        match i {
            0 => {}
            1 if pieces.len() == 2 => {
                buf.push(' ');
                buf.push_str(last);
                buf.push(' ');
            }
            i if i + 1 == pieces.len() => {
                buf.push_str(", ");
                buf.push_str(last);
                buf.push(' ');
            }
            _ => buf.push_str(", "),
        }
        buf.push_str(part.as_ref());
    }
    buf
}

pub trait Repr {
    fn repr(&self, vm: &dyn Vm) -> EcoString;
}
