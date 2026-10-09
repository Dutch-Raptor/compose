//! Discovery and emission of closure-backed HIR functions.

use super::*;
use compose_syntax::ast::Lambda;

pub(super) fn source_lambdas<'a>(input: &'a Input<'_>) -> Result<Vec<(ExprId, Lambda<'a>)>, Error> {
    let report = input.checked_program().report();
    let mut lambdas = Vec::new();
    for module in &input.checked_program().graph().modules {
        collect_lambdas(module.body_node(), report, &mut lambdas)?;
    }
    Ok(lambdas)
}

fn collect_lambdas<'a>(
    node: &'a SyntaxNode,
    report: &compose_types::FileCheckResult,
    output: &mut Vec<(ExprId, Lambda<'a>)>,
) -> Result<(), Error> {
    for child in node.children() {
        if child
            .cast::<compose_syntax::ast::ModuleDecl<'_>>()
            .is_some()
        {
            continue;
        }
        if let Some(lambda) = child.cast::<Lambda<'_>>() {
            let expression = report
                .source
                .expression_ids
                .get_expr_id(lambda.span())
                .ok_or(Error::MissingFact {
                    span: lambda.span(),
                    fact: "lambda expression identity",
                })?;
            output.push((expression, lambda));
        }
        collect_lambdas(child, report, output)?;
    }
    Ok(())
}

#[allow(clippy::too_many_arguments)]
pub(super) fn emit_lambda(
    lambda: Lambda<'_>,
    expression: ExprId,
    report: &compose_types::FileCheckResult,
    function_ids: &HashMap<FunctionId, HirFunctionId>,
    lambda_ids: &HashMap<ExprId, HirFunctionId>,
    externals: &mut IdRegistry<FunctionId, ExternalDeclarationId>,
    types: &mut TypeLowerer,
    sources: &mut crate::source_map::SourceMap,
) -> Result<hir::Function, Error> {
    let typing = report
        .expressions
        .bodies
        .values()
        .find(|typing| typing.expression_types.contains_key(&expression))
        .ok_or(Error::MissingFact {
            span: lambda.span(),
            fact: "lambda body types",
        })?;
    let signature = typing
        .expression_types
        .get(&expression)
        .ok_or(Error::MissingFact {
            span: lambda.span(),
            fact: "lambda function type",
        })?;
    let compose_types::Type::Fn(parameter_types, result) = signature else {
        return Err(Error::MissingFact {
            span: lambda.span(),
            fact: "callable lambda type",
        });
    };
    if type_has_parameter(signature) {
        return Err(Error::Unsupported {
            span: lambda.span(),
            construct: "lambda depending on enclosing generic parameters",
        });
    }
    let mut emitter = BodyEmitter {
        report,
        typing,
        function_ids,
        lambda_ids,
        externals,
        types,
        sources,
        locals: EcoVec::new(),
        local_ids: HashMap::new(),
        nodes: EcoVec::new(),
        values: HashMap::new(),
        regions: EcoVec::new(),
    };
    for capture in typing.captures.get(&expression).into_iter().flatten() {
        let name = report
            .source
            .resolution
            .symbol_table
            .get(capture.binding)
            .map(|symbol| symbol.name.clone().into());
        let ty = emitter.types.lower(&capture.ty)?;
        emitter.add_local(capture.binding, name, ty, false, lambda.span());
    }

    let mut parameters = EcoVec::new();
    for (syntax, declared) in lambda.params().children().zip(parameter_types) {
        let default = match syntax.kind() {
            ParamKind::Named(named) => {
                emitter.values.clear();
                let value = emitter.emit_expr(named.expr())?;
                let region = hir::Region {
                    nodes: std::mem::take(&mut emitter.nodes),
                    terminator: hir::Terminator::Yield(value),
                    source: Some(source(emitter.sources, named.expr().span())),
                };
                Some(emitter.add_region(region))
            }
            ParamKind::Pos(_) => None,
        };
        let name = syntax.name().ok_or(Error::Unsupported {
            span: syntax.span(),
            construct: "destructured lambda parameter",
        })?;
        let symbol = emitter.symbol(name.span())?;
        let local_ty = typing
            .binding_types
            .get(&symbol)
            .ok_or(Error::MissingFact {
                span: name.span(),
                fact: "lambda parameter binding type",
            })?;
        let local_ty = emitter.types.lower(local_ty)?;
        let local = emitter.add_local(
            symbol,
            Some(name.as_str().into()),
            local_ty,
            syntax.is_mut(),
            syntax.span(),
        );
        parameters.push(hir::Parameter {
            name: declared.name.clone().map(Into::into),
            local,
            ty: emitter.types.lower(&declared.ty)?,
            mode: lower_mode(declared.mode),
            default,
        });
    }
    let entry_region = emitter.emit_block(lambda.to_untyped(), RegionExit::Return)?;
    let entry = emitter.add_region(entry_region);
    let name = lambda.span().range().map_or_else(
        || "lambda@detached".into(),
        |range| eco_format!("lambda@{}..{}", range.start, range.end),
    );
    Ok(hir::Function {
        name,
        type_parameters: eco_vec![],
        locals: emitter.locals,
        parameters,
        result: emitter.types.lower(result)?,
        entry,
        regions: emitter.regions,
        source: Some(source(emitter.sources, lambda.span())),
    })
}

fn type_has_parameter(ty: &compose_types::Type) -> bool {
    match ty {
        compose_types::Type::Param(_) => true,
        compose_types::Type::App(_, arguments) => arguments.iter().any(type_has_parameter),
        compose_types::Type::Fn(parameters, result) => {
            parameters
                .iter()
                .any(|parameter| type_has_parameter(&parameter.ty))
                || type_has_parameter(result)
        }
        compose_types::Type::Int
        | compose_types::Type::Bool
        | compose_types::Type::Str
        | compose_types::Type::Unit
        | compose_types::Type::Never
        | compose_types::Type::Unknown(_) => false,
        compose_types::Type::Var(variable) => match *variable {},
    }
}
