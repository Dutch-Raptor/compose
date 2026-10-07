//! Static-checking evaluation for Compose source and linked programs.
//!
//! Create a [`Machine`] from the embedding [`World`](compose_library::World).
//! Use [`eval_program`] for a discovered module graph, [`eval_source`] for an
//! already loaded standalone source, or [`eval_source_range`] for an authored
//! expression range. Program evaluation runs the checker before executing the
//! selected entry point and returns warnings separately from errors.
//!
//! The [`mod@test`] module provides the shortest path for executable examples:
//!
//! ```
//! use compose_eval::test::assert_eval_value;
//! use compose_library::Value;
//!
//! assert_eq!(assert_eval_value("1 + 2", "Int"), Value::Int(3));
//! ```

mod access;
mod evaluated;
mod expression;
mod program;
mod statement;
pub mod test;
mod vm;

pub use crate::vm::Machine;
use compose_library::diag::{IntoSourceDiagnostic, SourceDiagnostic, SourceResult, Warned};
use compose_library::{Value, Vm};
use compose_syntax::{Source, Span};
use ecow::{EcoVec, eco_vec};
pub use evaluated::Evaluated;
pub use program::{eval_function, eval_program};
use std::cmp::min;
use std::ops::Range;

/**
Represents a language construct that can be evaluated. Examples are expressions and statements.

Evaluation may:
  - Have side effects like writing to stdout or writing to a file.
  - Allocate on the VM-managed heap.
  - Trigger flow control (break, continue, return).
  - Introduce lexical or flow bindings.

# Contract

## Scope management
Implementors that enter **lexical** or **flow** scopes must leave these scopes before returning from [`Eval::eval`].

To make this less error-prone, [`Machine`] provides several helpers:
- [`Machine::in_lexical_scope`]
- [`Machine::new_lexical_scope_guard`]
- [`Machine::in_flow_scope_guard`]
- [`Machine::new_flow_scope_guard`]

To read more about the rationale behind scope usage see [`compose_library::foundations::scope::Scopes`].

*Example: Evaluating a code block*

```rust,ignore
use compose_eval::{Eval, Machine};
use compose_library::diag::SourceResult;
use compose_syntax::ast::CodeBlock;
use crate::Evaluated;

impl Eval for CodeBlock<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let flow = vm.flow.take();
        let mut result = Evaluated::unit();

        let statements = self.statements();

        // in_lexical_scope enters a scope for the duration of the closure
        vm.in_lexical_scope(|vm| {
            for statement in statements {
                result = statement.eval(vm)?;
                if vm.flow.is_some() {
                    break;
                }
            }
            SourceResult::Ok(())
        })?;

        if let Some(flow) = flow {
            vm.flow = Some(flow);
        }

        Ok(result)
    }
}
```


## Any interaction with the outside world should go through the [`compose_library::World`] trait object in the [`Machine::engine`].

This is required to uphold the sandbox in which compose is evaluated and allows implementations to work in
any situation is used in.

*Example: writing to stdout*

```rust,ignore
# use compose_eval::{Eval, Machine, Evaluated};
# use compose_syntax::{Span};
# use compose_library::diag::{At, SourceResult};
struct WriteToStdout { span: Span }

impl Eval for WriteToStdout {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        vm
            .engine
            .world
            .write(&mut |write| write!(write, "Hello, world from Compose!"))
            .map_err(|e| format!("An error occurred while writing to stdout: {}", e))
            .at(self.span)?;

        Ok(Evaluated::unit())
    }
}
```

## Temporary values need to be rooted while performing GC

A value returned from an evaluation may not yet be rooted yet. Any values on the stack within the [`Eval::eval`]
function must be rooted while performing GC.

Use [`Machine::temp_root_guard`] or [`Machine::temp_root_scope`] to open a temporary root scope. Then track
any temporary values with [`Machine::track_tmp_root`].

*Example: GC after evaluating a statement*

```rust,ignore
use compose_eval::{Eval, Machine, Evaluated};
use compose_library::{Binding, IntoValue, Module, diag::SourceResult};
use compose_syntax::{ast};

impl Eval for ast::Statement<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        // This might return a value with a heap allocation.
        // The VM might not yet know about it if it is not bound in any scope.
        // But the value might still be used after this statement.
        let result = match self {
            ast::Statement::Expr(e) => e.eval(vm),
            // ...
            _ => unimplemented!()
        };

        // Temporarily root the value to ensure it is not GCed before we use it.
        vm.temp_root_scope(|vm| {
            if let Ok(result) = &result {
                vm.track_tmp_root(result.value());
            }

            vm.maybe_gc();
            Ok(())
        })?;

        result
    }
}
```
*/

/// Evaluates one syntax node using `vm` and returns its value plus value-discard state.
pub trait Eval {
    /// Performs the node's runtime effects or returns source diagnostics.
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated>;
}

/// Statically validates and evaluates every root node in `source`.
///
/// `source` must be the current entrypoint snapshot owned by the machine's world.
/// Syntax/type failures produce diagnostics and no statements are executed.
pub fn eval_source(source: &Source, vm: &mut Machine) -> Warned<SourceResult<Value>> {
    eval_source_range(source, 0..usize::MAX, vm)
}

/// Loads and evaluates the entrypoint from the machine's world.
pub fn eval(vm: &mut Machine) -> Warned<SourceResult<Value>> {
    let entry_point = vm.engine().world.entry_point();
    let source = match vm.engine().world.source(entry_point) {
        Ok(source) => source,
        Err(err) => {
            return Warned::new(Err(eco_vec!(err.into_source_diagnostic(Span::detached()))));
        }
    };

    eval_source(&source, vm)
}

/// Statically validates a source and evaluates a half-open range of root nodes.
///
/// Range bounds are clamped to the number of root children. The returned value
/// is the final selected statement's value, or Unit for an empty range.
pub fn eval_source_range(
    source: &Source,
    eval_range: Range<usize>,
    vm: &mut Machine,
) -> Warned<SourceResult<Value>> {
    let mut result = Value::unit();
    let world = vm.engine.world;
    if source.id() != world.entry_point()
        || world
            .source(source.id())
            .map_or(true, |current| current.text() != source.text())
    {
        return Warned::new(Err(eco_vec!(compose_library::error!(
            source.root_node().span(),
            "evaluation source must match the world's entrypoint snapshot"
        ))));
    }

    let nodes = source.root_node().to_children();
    let range_start = min(eval_range.start, nodes.len());
    let range_end = min(eval_range.end, nodes.len());

    let nodes = nodes.get(range_start..range_end).unwrap();
    let errors = nodes
        .iter()
        .flat_map(|n| n.errors())
        .map(|e| e.into())
        .collect::<EcoVec<SourceDiagnostic>>();

    let syntax_warnings = nodes
        .iter()
        .flat_map(|n| n.warnings())
        .map(|e| e.into())
        .collect::<EcoVec<SourceDiagnostic>>();

    if !errors.is_empty() {
        return Warned::new(Err(errors)).with_warnings(syntax_warnings);
    }
    for node in nodes {
        if let Err(error) = expression::reject_unlinked_items(node) {
            return Warned::new(Err(error)).with_warnings(syntax_warnings);
        }
    }

    // Source-based evaluation never bypasses static validation.
    let report = match compose_types::check_file(vm.engine.world) {
        Ok(report) => report,
        Err(error) => {
            return Warned::new(Err(eco_vec!(
                error.into_source_diagnostic(source.root_node().span())
            )));
        }
    };
    let errors = report.source_diagnostics();
    if !errors.is_empty() {
        return Warned::new(Err(errors.into_iter().collect()))
            .with_warnings(report.messages.warnings.into());
    }
    {
        vm.load_checked_interfaces(&report);
        for (expr, interface) in &report.expressions.interface_dispatch {
            if let Some(span) = report.source.expression_ids.get_span(*expr) {
                vm.interface_dispatch.insert(span, interface.to_string());
            }
        }
        for body in report.expressions.bodies.values() {
            for (expr, (_, interface, _)) in &body.coercions {
                if let Some(span) = report.source.expression_ids.get_span(*expr) {
                    vm.coercions.insert(span, interface.to_string());
                }
            }
        }
    }

    let implementations: Vec<_> = nodes
        .iter()
        .filter_map(|node| node.cast::<compose_syntax::ast::ImplBlock>())
        .collect();

    for node in nodes {
        if let Some(class) = node.cast::<compose_syntax::ast::ClassDecl>()
            && let Err(err) = expression::eval_class_with_impls(class, vm, &implementations)
        {
            return build_err(&syntax_warnings, vm, err);
        }
    }

    let functions: Vec<_> = nodes
        .iter()
        .filter(|node| node.cast::<compose_syntax::ast::FnItem>().is_some())
        .cloned()
        .collect();
    if let Err(err) = expression::define_functions(&functions, vm) {
        return build_err(&syntax_warnings, vm, err);
    }
    if let Err(err) = expression::define_interfaces(nodes, vm) {
        return build_err(&syntax_warnings, vm, err);
    }
    for node in nodes {
        let Some(statement) = node.cast::<compose_syntax::ast::Statement>() else {
            continue;
        };

        result = match statement.eval(vm) {
            Ok(value) => value.value,
            Err(err) => return build_err(&syntax_warnings, vm, err),
        };
    }

    let mut warnings = vm.sink_mut().take_warnings();
    warnings.extend_from_slice(&syntax_warnings);

    Warned::new(Ok(result)).with_warnings(warnings)
}

/// Combines runtime errors with pending VM and syntax warnings.
///
/// Taking the VM warnings drains them from the machine.
pub fn build_err(
    syntax_warnings: &[SourceDiagnostic],
    vm: &mut Machine,
    errs: EcoVec<SourceDiagnostic>,
) -> Warned<SourceResult<Value>> {
    let mut warnings = vm.sink_mut().take_warnings();
    warnings.extend_from_slice(syntax_warnings);

    Warned::new(Err(errs)).with_warnings(warnings)
}
