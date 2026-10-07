//! Checked application startup. Static declarations are linked by compiler
//! identity, never by a flattened name namespace or module-load execution.
use crate::{Machine, build_err, expression};
use compose_library::Value;
use compose_library::diag::{IntoSourceDiagnostic, SourceResult, Warned};
use compose_library::foundations::args::Args;
use compose_project::ModuleGraph;
use compose_resolve::program::{DeclarationId, DeclarationKind};
use compose_syntax::Span;
use compose_syntax::ast::{AstNode, ClassDecl, FnItem, ImplBlock, InterfaceDecl};
use ecow::eco_vec;

/// Check the complete declared tree before linking declarations and calling its
/// root `main`. Explicit standalone evaluation remains a separate API.
pub fn eval_program(graph: &ModuleGraph, vm: &mut Machine) -> Warned<SourceResult<Value>> {
    eval_function(graph, vm, &["main"])
}

/// Check and link the ordinary program, then invoke a selected parameterless
/// function. Used by typed body fixtures without weakening `main`'s contract.
pub fn eval_function(
    graph: &ModuleGraph,
    vm: &mut Machine,
    path: &[&str],
) -> Warned<SourceResult<Value>> {
    let report = match compose_types::check_program(vm.engine.world, graph) {
        Ok(report) => report,
        Err(error) => {
            return Warned::new(Err(eco_vec![
                error.into_source_diagnostic(Span::detached())
            ]));
        }
    };
    if !report.is_valid() {
        return Warned::new(Err(report.source_diagnostics().into_iter().collect()))
            .with_warnings(report.messages.warnings.into_iter().collect());
    }
    let program = report
        .source
        .resolution
        .program
        .as_ref()
        .expect("program checking has a declaration index");
    vm.program_mode = true;
    vm.linked_symbols.clear();
    vm.linked_values.clear();
    vm.linked_names.clear();
    vm.linked_owners.clear();
    vm.interface_witnesses.clear();
    vm.interface_specs.retain(|name, _| name == "Display");
    vm.coercions.clear();
    vm.interface_dispatch.clear();
    vm.checked_interfaces = Default::default();
    vm.load_checked_interfaces(&report);
    let symbols: std::collections::HashSet<_> = program.symbols.iter().copied().collect();
    for (expr, symbol) in &report.source.resolution.expr_to_symbol {
        let symbol = report.source.resolution.symbol_table.canonical(*symbol);
        if symbols.contains(&symbol) {
            if let Some(span) = report.source.expression_ids.get_span(*expr) {
                vm.linked_symbols.insert(span, symbol);
            }
        }
    }
    for (id, declaration) in program.index.declarations.iter().enumerate() {
        vm.linked_names.insert(
            declaration.name_span,
            program.index.qualified_name(DeclarationId(id)),
        );
    }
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

    let result = vm.with_frame(|vm| {
        // Types exist before any callable is invoked. Each module gets an
        // isolated temporary construction scope; linked values outlive it.
        for module in &graph.modules {
            vm.in_lexical_scope(|vm| {
                let implementations: Vec<_> = module
                    .body_node()
                    .children()
                    .filter_map(|node| node.cast::<ImplBlock>())
                    .collect();
                for class in module
                    .body_node()
                    .children()
                    .filter_map(|node| node.cast::<ClassDecl>())
                {
                    expression::eval_class_with_impls(class, vm, &implementations)?;
                    let value = vm
                        .get(class.name().as_str())
                        .expect("class just defined")
                        .read()
                        .clone();
                    let symbol = vm.linked_symbols[&class.name().span()];
                    vm.linked_values.insert(symbol, value);
                }
                Ok::<_, ecow::EcoVec<compose_library::SourceDiagnostic>>(())
            })?;
        }
        for module in &graph.modules {
            vm.in_lexical_scope(|vm| {
                let functions: Vec<_> = module
                    .body_node()
                    .children()
                    .filter(|node| node.cast::<FnItem>().is_some())
                    .cloned()
                    .collect();
                expression::define_functions(&functions, vm)?;
                for node in &functions {
                    let item = node.cast::<FnItem>().unwrap();
                    let value = vm
                        .get(item.name().as_str())
                        .expect("function just defined")
                        .read()
                        .clone();
                    vm.linked_values
                        .insert(vm.linked_symbols[&item.name().span()], value);
                }
                // Interface contracts precede witness construction too.
                let interfaces: Vec<_> = module
                    .body_node()
                    .children()
                    .filter(|node| node.cast::<InterfaceDecl>().is_some())
                    .cloned()
                    .collect();
                expression::define_interfaces(&interfaces, vm)?;
                for node in &interfaces {
                    let item = node.cast::<InterfaceDecl>().unwrap();
                    let value = vm
                        .get(item.name().as_str())
                        .expect("interface just defined")
                        .read()
                        .clone();
                    vm.linked_values
                        .insert(vm.linked_symbols[&item.name().span()], value);
                }
                Ok::<_, ecow::EcoVec<compose_library::SourceDiagnostic>>(())
            })?;
        }
        for module in &graph.modules {
            let implementations: Vec<_> = module
                .body_node()
                .children()
                .filter(|node| node.cast::<ImplBlock>().is_some())
                .cloned()
                .collect();
            vm.in_lexical_scope(|vm| expression::define_interfaces(&implementations, vm))?;
        }
        let id = program
            .index
            .resolve_path(compose_project::ModuleId(0), path)
            .map_err(|_| {
                eco_vec![compose_library::error!(
                    Span::detached(),
                    "entry function does not exist"
                )]
            })?;
        if !matches!(
            program.index.declarations[id.0].kind,
            DeclarationKind::Function
        ) {
            return Err(eco_vec![compose_library::error!(
                program.index.declarations[id.0].span,
                "entry must be a function"
            )]);
        }
        let Value::Func(main) = vm.linked_values[&program.symbols[id.0]].clone() else {
            unreachable!()
        };
        main.call(
            vm,
            Args {
                span: program.index.declarations[id.0].span,
                items: eco_vec![],
            },
        )
    });
    vm.program_mode = false;
    match result {
        Err(errors) => build_err(&report.messages.warnings, vm, errors),
        Ok(value) => {
            let mut warnings = vm.sink_mut().take_warnings();
            warnings.extend(report.messages.warnings);
            Warned::new(Ok(value)).with_warnings(warnings)
        }
    }
}
