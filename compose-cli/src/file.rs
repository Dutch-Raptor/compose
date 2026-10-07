//! Program discovery, checking, and execution for the file command.

use crate::FileArgs;
use crate::error::CliError;
use crate::repl::print_tokens;
use crate::world::SystemWorld;
use compose_eval::Machine;
use compose_library::diag::Warned;

pub fn file(args: FileArgs) -> Result<(), CliError> {
    let file = args.file;
    let world = SystemWorld::from_file(file)?;
    let mut vm = Machine::new(&world);
    let source = world.entry_point_source()?;

    if args.print_tokens {
        print_tokens(source.text(), source.id())
    }

    if args.print_ast {
        println!("AST: {:#?}\n", source.root_node());
    }

    let graph = world.module_graph()?;
    let Warned { value, warnings } = compose_eval::eval_program(&graph, &mut vm);

    if let Err(err) = value {
        crate::print_diagnostics(&world, &err, &warnings).expect("failed to print diagnostics");
        return Err(CliError::Execution);
    }

    crate::print_diagnostics(&world, &[], &warnings).expect("failed to print diagnostics");

    Ok(())
}
