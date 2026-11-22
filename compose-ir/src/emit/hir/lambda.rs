//! Discovery and emission of closure-backed HIR functions.

#![allow(
    clippy::or_fun_call,
    reason = "emission errors are small values and eager construction keeps missing-fact paths legible"
)]

use super::{
    AstNode, BodyEmitter, EcoVec, Error, ExprId, Input, ParamKind, ProgramEmitter, RegionExit,
    SyntaxNode, eco_format, eco_vec, hir, lower_mode, source,
};
use compose_syntax::ast::Lambda;

pub(super) fn source_lambdas<'a>(input: &'a Input<'_>) -> Result<Vec<(ExprId, Lambda<'a>)>, Error> {
    let report = input.checked_program().report();
    let mut lambdas = Vec::new();
    for (_, module) in input.checked_program().graph().modules() {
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
                .source()
                .expression_ids()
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

pub(super) fn emit_lambda(
    program: &mut ProgramEmitter<'_>,
    lambda: Lambda<'_>,
    expression: ExprId,
) -> Result<hir::Function, Error> {
    let typing = program
        .report
        .expressions()
        .bodies()
        .values()
        .find(|typing| typing.expression_types().contains_key(&expression))
        .ok_or(Error::MissingFact {
            span: lambda.span(),
            fact: "lambda body types",
        })?;
    let signature = typing
        .expression_types()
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
    let mut emitter = program.body_emitter(typing);
    for capture in typing.captures().get(&expression).into_iter().flatten() {
        let name = emitter
            .report
            .source()
            .resolution()
            .symbol_table()
            .get(capture.binding)
            .map(|symbol| symbol.name.clone());
        let ty = emitter.types.lower(&capture.ty)?;
        emitter.add_local(capture.binding, name, ty, false, lambda.span());
    }

    let parameters = emit_parameters(&mut emitter, lambda, parameter_types)?;
    let entry_region = emitter.emit_block(lambda.to_untyped(), RegionExit::Return)?;
    let entry = emitter.add_region(entry_region);
    let name = lambda.span().range().map_or_else(
        || "lambda@detached".into(),
        |range| eco_format!("lambda@{}..{}", range.start, range.end),
    );
    Ok(hir::Function {
        evidence_parameters: eco_vec![],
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

/// Emits a lambda's parameters and isolated default-value regions.
fn emit_parameters(
    emitter: &mut BodyEmitter<'_, '_>,
    lambda: Lambda<'_>,
    parameter_types: &[compose_typeinfo::FunctionParameter<compose_types::Type>],
) -> Result<EcoVec<hir::Parameter>, Error> {
    let mut parameters = EcoVec::new();
    for (syntax, declared) in lambda.params().children().zip(parameter_types) {
        let default = match syntax.kind() {
            ParamKind::Defaulted(named) => {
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
        let local_ty = emitter
            .typing
            .binding_types()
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
    Ok(parameters)
}

fn type_has_parameter(ty: &compose_types::Type) -> bool {
    match ty {
        compose_types::Type::Param(_) => true,
        compose_types::Type::Projection(projection) => {
            projection.components().any(type_has_parameter)
        }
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
        | compose_types::Type::Unknown(_)
        | compose_types::Type::Var(_) => false,
    }
}
