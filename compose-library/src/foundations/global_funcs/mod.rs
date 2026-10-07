//! Native functions installed in the default global scope.
//!
//! The module supplies output, panic, and assertion behavior. Applications add
//! host-specific functions to their [`Library`](crate::Library) rather than
//! modifying this standard set.

use crate::Value;
use crate::diag::At;
use compose_macros::func;
use ecow::EcoString;
use std::io::Write;

mod assertions;

pub use assertions::*;
use compose_library::vm::Vm;

#[func(signature = "(Display) -> !")]
pub fn panic(vm: &mut dyn Vm, msg: Value) -> compose_library::SourceResult<()> {
    compose_library::diag::bail!(
        compose_syntax::Span::detached(),
        "Panic: {}",
        msg.display(vm)?
    );
}

#[func]
pub fn print(
    vm: &mut dyn Vm,
    #[variadic(interface = ComposeDisplay)] print_args: Vec<Value>,
) -> compose_library::SourceResult<()> {
    let joined = join_args(&print_args, vm)?;
    vm.engine()
        .world
        .write(&mut |wtr: &mut dyn Write| write!(wtr, "{joined}"))
        .map_err(|e| ecow::EcoString::from(e.to_string()))
        .at(compose_syntax::Span::detached())
}
#[func]
pub fn println(
    vm: &mut dyn Vm,
    #[variadic(interface = ComposeDisplay)] print_args: Vec<Value>,
) -> compose_library::SourceResult<()> {
    let joined = join_args(&print_args, vm)?;
    vm.engine()
        .world
        .write(&mut |wtr: &mut dyn Write| writeln!(wtr, "{joined}"))
        .map_err(|e| ecow::EcoString::from(e.to_string()))
        .at(compose_syntax::Span::detached())
}

fn join_args(args: &[Value], vm: &mut dyn Vm) -> compose_library::SourceResult<EcoString> {
    let mut joined = EcoString::new();
    for (index, arg) in args.iter().enumerate() {
        if index != 0 {
            joined.push(' ');
        }
        joined.push_str(&arg.display(vm)?);
    }
    Ok(joined)
}
