//! Structured HIR construction from a valid checked source snapshot.

#![allow(
    clippy::or_fun_call,
    reason = "emission errors are small values and eager construction keeps missing-fact paths legible"
)]

use super::{Input, TypeError, TypeLowerer, collect_types};
use crate::hir;
use crate::source_map::SourceOrigin;
use crate::{HirFunctionId, LocalId, NodeId, RegionId, SourceId, TypeId};
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::ast::{
    Arg, AssignOp, AstNode, BinOp, CodeBlock, Condition, Expr, FnItem, ParamKind, Pattern,
    Statement, UnOp, code_statements,
};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::{FieldId, FunctionId};
use compose_types::{NormalizedArgument, PlaceCapability, TypingResult};
use ecow::{EcoString, EcoVec, eco_format, eco_vec};
use std::collections::HashMap;

mod externals;
mod lambda;

/// Failure to translate valid checked syntax into HIR.
#[derive(Debug)]
pub enum Error {
    /// A checked semantic type could not cross the valid-only seam.
    Type(TypeError),
    /// A required checked fact is absent or inconsistent with the source snapshot.
    MissingFact { span: Span, fact: &'static str },
    /// The construct is valid today but its HIR operation is not implemented yet.
    Unsupported { span: Span, construct: &'static str },
    /// Emission produced structurally invalid HIR.
    Invalid(crate::verify::Error),
}

impl From<TypeError> for Error {
    fn from(error: TypeError) -> Self {
        Self::Type(error)
    }
}

/// Joins checked callable identities to the functions retained by this HIR program.
struct CallableIds {
    /// Source declarations, including inherent and interface implementation methods.
    functions: HashMap<FunctionId, HirFunctionId>,
    /// Lambda code declarations keyed by their owning source expression.
    lambdas: HashMap<ExprId, HirFunctionId>,
}

impl CallableIds {
    fn new(
        functions: &[(FnItem<'_>, FunctionId)],
        lambdas: &[(ExprId, compose_syntax::ast::Lambda<'_>)],
    ) -> Self {
        let function_ids = functions
            .iter()
            .enumerate()
            .map(|(index, (_, function))| (*function, HirFunctionId::from_index(index)))
            .collect();
        let lambda_ids = lambdas
            .iter()
            .enumerate()
            .map(|(index, (expression, _))| {
                (
                    *expression,
                    HirFunctionId::from_index(functions.len() + index),
                )
            })
            .collect();
        Self {
            functions: function_ids,
            lambdas: lambda_ids,
        }
    }
}

/// Program-wide type, callable, linkage, and provenance ownership shared across bodies.
struct ProgramEmitter<'report> {
    /// Valid-only callable decisions shared by all emitted bodies.
    checked: &'report compose_types::CheckedProgram,
    report: &'report compose_types::FileCheckResult,
    callables: CallableIds,
    externals: externals::ExternalDeclarations,
    types: TypeLowerer,
    sources: crate::source_map::SourceMap,
}

/// Emits structured generic HIR from a valid checked program.
///
/// The adapter reads syntax only for authored structure and evaluation order.
/// Types, call normalization, symbol selection, generic substitutions, and
/// implementation evidence come exclusively from the checked report.
///
/// # Errors
///
/// Returns [`Error::Unsupported`] while a valid language construct has no HIR
/// operation yet, and reports missing checked facts instead of reconstructing
/// them from syntax.
pub fn emit(input: &Input<'_>) -> Result<hir::Program, Error> {
    let checked = input.checked_program();
    let report = checked.report();
    let functions = source_functions(input)?;
    let lambdas = lambda::source_lambdas(input)?;
    let mut emitter = ProgramEmitter {
        checked,
        report,
        callables: CallableIds::new(&functions, &lambdas),
        externals: externals::ExternalDeclarations::default(),
        types: collect_types(input)?,
        sources: crate::source_map::SourceMap::default(),
    };
    let mut emitted_functions = EcoVec::with_capacity(functions.len());
    let classes = emit_class_layouts(report, &mut emitter.types)?;

    for (item, function_id) in functions {
        emitted_functions.push(emitter.emit_function(item, function_id)?);
    }
    for (expression, lambda) in lambdas {
        emitted_functions.push(lambda::emit_lambda(&mut emitter, lambda, expression)?);
    }
    let implementations = emit_implementations(report, &mut emitter.types)?;
    let binders = emit_binders(report, &emitter.types);
    let interfaces = emit_interfaces(report, &mut emitter.types)?;
    let program = hir::Program {
        types: emitter.types.finish(),
        sources: emitter.sources,
        classes,
        functions: emitted_functions,
        externals: emitter.externals.finish(),
        implementations,
        binders,
        interfaces,
    };
    crate::verify::verify_hir(&program).map_err(Error::Invalid)?;
    Ok(program)
}

fn emit_class_layouts(
    report: &compose_types::FileCheckResult,
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::ClassLayout>, Error> {
    report
        .declarations()
        .class_layouts()
        .iter()
        .map(|layout| {
            Ok(hir::ClassLayout {
                ty: types.lower_declared(&layout.ty)?,
                type_parameters: layout
                    .type_parameters
                    .iter()
                    .map(|parameter| {
                        types.parameter(*parameter).ok_or(Error::MissingFact {
                            span: Span::detached(),
                            fact: "class generic binder IR identity",
                        })
                    })
                    .collect::<Result<_, _>>()?,
                fields: layout
                    .fields
                    .iter()
                    .map(|field| {
                        Ok(hir::ClassField {
                            name: field.name.clone().into(),
                            ty: types.lower_declared(&field.ty)?,
                            source: None,
                        })
                    })
                    .collect::<Result<_, Error>>()?,
                source: None,
            })
        })
        .collect()
}

/// Lowers witness contracts without selecting or solving implementation evidence.
fn emit_bounds(
    bounds: &[(
        compose_types::DeclaredType,
        compose_types::DeclaredType,
        compose_typeinfo::EvidenceMode,
    )],
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::EvidenceRequirement>, Error> {
    bounds
        .iter()
        .map(|(target, interface, mode)| {
            Ok(hir::EvidenceRequirement {
                target: types.lower_declared(target)?,
                interface: types.lower_declared(interface)?,
                concrete: *mode == compose_typeinfo::EvidenceMode::Concrete,
            })
        })
        .collect()
}

/// Retains implementation contracts in their checked identity order.
fn emit_implementations(
    report: &compose_types::FileCheckResult,
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::Implementation>, Error> {
    report
        .declarations()
        .implementations()
        .iter()
        .map(|implementation| {
            Ok(hir::Implementation {
                type_parameters: {
                    let mut parameters = std::collections::BTreeSet::new();
                    compose_typeinfo::coherence::parameters(&implementation.target, &mut |id| {
                        parameters.insert(id);
                    });
                    compose_typeinfo::coherence::parameters(&implementation.interface, &mut |id| {
                        parameters.insert(id);
                    });
                    let mut parameters: Vec<_> = parameters.into_iter().collect();
                    parameters.sort_by_key(|parameter| {
                        let declaration = report.declarations().binders()[parameter];
                        (declaration.owner, declaration.index)
                    });
                    parameters
                        .into_iter()
                        .map(|parameter| {
                            types
                                .parameter(parameter)
                                .expect("registered implementation binder")
                        })
                        .collect()
                },
                provides: hir::EvidenceRequirement {
                    target: types.lower_declared(&implementation.target)?,
                    interface: types.lower_declared(&implementation.interface)?,
                    concrete: true,
                },
                requirements: emit_bounds(&implementation.bounds, types)?,
            })
        })
        .collect()
}

/// Retains declaring binder groups independently of callable inheritance.
fn emit_binders(
    report: &compose_types::FileCheckResult,
    types: &TypeLowerer,
) -> EcoVec<hir::BinderDeclaration> {
    let mut groups: std::collections::BTreeMap<_, Vec<_>> = std::collections::BTreeMap::new();
    for (parameter, declaration) in report.declarations().binders() {
        groups.entry(declaration.owner).or_default().push((
            declaration.index,
            types
                .parameter(*parameter)
                .expect("registered generic binder"),
        ));
    }
    groups
        .into_values()
        .map(|mut group| {
            group.sort_by_key(|(index, _)| *index);
            hir::BinderDeclaration {
                parameters: group.into_iter().map(|(_, parameter)| parameter).collect(),
            }
        })
        .collect()
}

/// Exports interface slots without performing member selection during emission.
fn emit_interfaces(
    report: &compose_types::FileCheckResult,
    types: &mut TypeLowerer,
) -> Result<EcoVec<hir::InterfaceDeclaration>, Error> {
    let mut interfaces: EcoVec<_> = report
        .declarations()
        .interfaces()
        .iter()
        .map(|(name, layout)| {
            let interface = compose_types::DeclaredType::App(
                name.clone(),
                layout
                    .parameters
                    .iter()
                    .map(|parameter| compose_types::DeclaredType::Param(*parameter))
                    .collect(),
            );
            let methods = layout
                .dynamic_methods
                .iter()
                .map(|method| {
                    let signature = report
                        .function(*method)
                        .expect("interface callable signature")
                        .signature;
                    let mut parameters = signature.parameters.clone();
                    if let Some(receiver) = parameters.first_mut() {
                        receiver.ty = interface.clone();
                    }
                    types
                        .lower_declared(&compose_types::DeclaredType::Fn(
                            parameters,
                            Box::new(signature.result.clone()),
                        ))
                        .map_err(Error::from)
                })
                .collect::<Result<_, _>>()?;
            Ok(hir::InterfaceDeclaration {
                ty: types.lower_declared(&interface)?,
                type_parameters: layout
                    .parameters
                    .iter()
                    .map(|parameter| {
                        types
                            .parameter(*parameter)
                            .expect("registered interface binder")
                    })
                    .collect(),
                methods,
            })
        })
        .collect::<Result<_, Error>>()?;
    interfaces.make_mut().sort_by_key(|interface| interface.ty);
    Ok(interfaces)
}

fn source_functions<'a>(input: &'a Input<'_>) -> Result<Vec<(FnItem<'a>, FunctionId)>, Error> {
    let report = input.checked_program().report();
    let mut items = Vec::new();
    for (_, module) in input.checked_program().graph().modules() {
        collect_functions(module.body_node(), &mut items);
    }
    items
        .into_iter()
        .map(|item| {
            let name = item.try_name().ok_or(Error::MissingFact {
                span: item.span(),
                fact: "function name",
            })?;
            let expression = report
                .source()
                .expression_ids()
                .get_expr_id(name.span())
                .ok_or(Error::MissingFact {
                    span: name.span(),
                    fact: "function name identity",
                })?;
            let symbol = report
                .source()
                .resolution()
                .expr_to_symbol()
                .get(&expression)
                .copied()
                .ok_or(Error::MissingFact {
                    span: name.span(),
                    fact: "resolved function symbol",
                })?;
            let symbols = report.source().resolution().symbol_table();
            let canonical = symbols.canonical(symbol);
            let function = symbols.function_id(canonical).ok_or(Error::MissingFact {
                span: name.span(),
                fact: "function declaration identity",
            })?;
            Ok((item, function))
        })
        .collect()
}

fn collect_functions<'a>(node: &'a SyntaxNode, output: &mut Vec<FnItem<'a>>) {
    for child in node.children() {
        if let Some(function) = child.cast::<FnItem<'_>>() {
            if function.try_body().is_some() {
                output.push(function);
            }
        } else if child
            .cast::<compose_syntax::ast::ModuleDecl<'_>>()
            .is_some()
        {
            // Each declared module is visited through its own graph node.
            continue;
        }
        collect_functions(child, output);
    }
}

impl<'report> ProgramEmitter<'report> {
    /// Starts emission for one checked body while sharing program-wide identities.
    fn body_emitter<'a>(&'a mut self, typing: &'report TypingResult) -> BodyEmitter<'a, 'report> {
        BodyEmitter {
            checked: self.checked,
            report: self.report,
            typing,
            function_ids: &self.callables.functions,
            lambda_ids: &self.callables.lambdas,
            externals: &mut self.externals,
            types: &mut self.types,
            sources: &mut self.sources,
            locals: EcoVec::new(),
            local_ids: HashMap::new(),
            nodes: EcoVec::new(),
            values: HashMap::new(),
            regions: EcoVec::new(),
        }
    }

    fn emit_function(
        &mut self,
        item: FnItem<'_>,
        function_id: FunctionId,
    ) -> Result<hir::Function, Error> {
        let signature = self
            .report
            .declarations()
            .signatures()
            .get(&function_id)
            .ok_or(Error::MissingFact {
                span: item.span(),
                fact: "function signature",
            })?;
        let body_id = self
            .report
            .source()
            .expression_ids()
            .get_expr_id(item.span())
            .ok_or(Error::MissingFact {
                span: item.span(),
                fact: "function body identity",
            })?;
        let typing =
            self.report
                .expressions()
                .bodies()
                .get(&body_id)
                .ok_or(Error::MissingFact {
                    span: item.span(),
                    fact: "function body types",
                })?;
        let evidence_parameters = emit_bounds(&signature.bounds, &mut self.types)?;
        let mut emitter = self.body_emitter(typing);

        let parameters = emitter.emit_function_parameters(item, &signature.parameters)?;
        let body = item.try_body().ok_or(Error::MissingFact {
            span: item.span(),
            fact: "function body",
        })?;
        let entry_region = emitter.emit_block(body.to_untyped(), RegionExit::Return)?;
        let entry = emitter.add_region(entry_region);
        let symbol = emitter
            .report
            .source()
            .resolution()
            .symbol_table()
            .get(function_id)
            .expect("checked function identity")
            .metadata();
        let module = emitter
            .report
            .source()
            .resolution()
            .modules()
            .iter()
            .find(|module| module.id == symbol.module_id)
            .map_or("root", |module| module.name.as_str());
        Ok(hir::Function {
            evidence_parameters,
            name: eco_format!("{module}::{}", symbol.name),
            type_parameters: signature
                .type_parameters
                .iter()
                .map(|parameter| {
                    emitter
                        .types
                        .parameter(*parameter)
                        .ok_or(Error::MissingFact {
                            span: item.span(),
                            fact: "generic binder IR identity",
                        })
                })
                .collect::<Result<_, _>>()?,
            locals: emitter.locals,
            parameters,
            result: emitter.types.lower_declared(&signature.result)?,
            entry,
            regions: emitter.regions,
            source: Some(source(emitter.sources, item.span())),
        })
    }
}

/// One function's storage, values, and regions with access to immutable checked facts.
struct BodyEmitter<'a, 'report> {
    /// Complete immutable decisions for normalized checked calls.
    checked: &'report compose_types::CheckedProgram,
    report: &'report compose_types::FileCheckResult,
    typing: &'report TypingResult,
    function_ids: &'a HashMap<FunctionId, HirFunctionId>,
    lambda_ids: &'a HashMap<ExprId, HirFunctionId>,
    externals: &'a mut externals::ExternalDeclarations,
    types: &'a mut TypeLowerer,
    sources: &'a mut crate::source_map::SourceMap,
    locals: EcoVec<hir::Local>,
    local_ids: HashMap<SymbolId, LocalId>,
    nodes: EcoVec<hir::Node>,
    values: HashMap<ExprId, NodeId>,
    regions: EcoVec<hir::Region>,
}

#[derive(Clone, Copy)]
enum RegionExit {
    Return,
    Yield,
    Continue,
}

impl BodyEmitter<'_, '_> {
    /// Emits authored parameters and their isolated default-value regions.
    fn emit_function_parameters(
        &mut self,
        item: FnItem<'_>,
        declared_parameters: &[compose_typeinfo::FunctionParameter<compose_types::DeclaredType>],
    ) -> Result<EcoVec<hir::Parameter>, Error> {
        let mut parameters = EcoVec::new();
        for (syntax, declared) in item.params().children().zip(declared_parameters) {
            let default = match syntax.kind() {
                ParamKind::Defaulted(named) => {
                    self.values.clear();
                    let value = self.emit_expr(named.expr())?;
                    let region = hir::Region {
                        nodes: std::mem::take(&mut self.nodes),
                        terminator: hir::Terminator::Yield(value),
                        source: Some(source(self.sources, named.expr().span())),
                    };
                    Some(self.add_region(region))
                }
                ParamKind::Pos(_) => None,
            };
            let name = syntax.name().ok_or(Error::Unsupported {
                span: syntax.span(),
                construct: "destructured function parameters",
            })?;
            let symbol = self.symbol(name.span())?;
            let local_ty = self
                .typing
                .binding_types()
                .get(&symbol)
                .ok_or(Error::MissingFact {
                    span: name.span(),
                    fact: "parameter binding type",
                })?;
            let local_ty = self.types.lower(local_ty)?;
            let local = self.add_local(
                symbol,
                Some(name.as_str().into()),
                local_ty,
                syntax.is_mut(),
                syntax.span(),
            );
            parameters.push(hir::Parameter {
                name: declared.name.clone().map(Into::into),
                local,
                ty: self.types.lower_declared(&declared.ty)?,
                mode: lower_mode(declared.mode),
                default,
            });
        }
        Ok(parameters)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "the source-ordered statement dispatch is one cohesive block-emission workflow"
    )]
    fn emit_block(&mut self, node: &SyntaxNode, exit: RegionExit) -> Result<hir::Region, Error> {
        self.values.clear();
        let mut last = None;
        let mut terminator = None;
        for statement in code_statements(node) {
            if terminator.is_some() {
                break;
            }
            match statement.statement {
                Statement::Expr(expression) => {
                    last = Some(self.emit_expr(expression)?);
                    if statement.discarded {
                        last = None;
                    }
                }
                Statement::Let(binding) => {
                    let Pattern::Single(Expr::Ident(name)) = binding.pattern() else {
                        return Err(Error::Unsupported {
                            span: binding.span(),
                            construct: "destructured local bindings",
                        });
                    };
                    let value =
                        self.emit_expr(binding.initial_value().ok_or(Error::Unsupported {
                            span: binding.span(),
                            construct: "uninitialized local bindings",
                        })?)?;
                    let symbol = self.symbol(name.span())?;
                    let ty =
                        self.typing
                            .binding_types()
                            .get(&symbol)
                            .ok_or(Error::MissingFact {
                                span: name.span(),
                                fact: "local binding type",
                            })?;
                    let ty = self.types.lower(ty)?;
                    let local = self.add_local(
                        symbol,
                        Some(name.as_str().into()),
                        ty,
                        binding.is_mut(),
                        binding.span(),
                    );
                    let unit = self.types.lower(&compose_types::Type::Unit)?;
                    last = Some(self.push(
                        unit,
                        hir::NodeKind::Initialize { local, value },
                        binding.span(),
                    ));
                    if statement.discarded {
                        last = None;
                    }
                }
                Statement::Return(ret) => {
                    terminator = Some(hir::Terminator::Return(
                        ret.value().map(|value| self.emit_expr(value)).transpose()?,
                    ));
                }
                Statement::Assign(assign) => {
                    if assign.op() != AssignOp::Assign {
                        return Err(Error::Unsupported {
                            span: assign.span(),
                            construct: "compound assignment",
                        });
                    }
                    let place = self.emit_store_place(assign.lhs())?;
                    let value = self.emit_expr(assign.rhs())?;
                    let unit = self.types.lower(&compose_types::Type::Unit)?;
                    last =
                        Some(self.push(unit, hir::NodeKind::Store { place, value }, assign.span()));
                    if statement.discarded {
                        last = None;
                    }
                }
                Statement::Break(stop) => {
                    if stop.value().is_some() {
                        return Err(Error::Unsupported {
                            span: stop.span(),
                            construct: "loop break value",
                        });
                    }
                    terminator = Some(hir::Terminator::Break(None));
                }
                Statement::Continue(_) => {
                    terminator = Some(hir::Terminator::Continue);
                }
                Statement::ModuleImport(import) => {
                    return Err(Error::Unsupported {
                        span: import.span(),
                        construct: "legacy module import statements",
                    });
                }
            }
        }
        let terminator = match (terminator, exit) {
            (Some(terminator), _) => terminator,
            (None, RegionExit::Return) => hir::Terminator::Return(last),
            (None, RegionExit::Yield) => {
                let value = match last {
                    Some(value) => value,
                    None => {
                        let unit = self.types.lower(&compose_types::Type::Unit)?;
                        self.push(unit, hir::NodeKind::Unit, node.span())
                    }
                };
                hir::Terminator::Yield(value)
            }
            (None, RegionExit::Continue) => hir::Terminator::Continue,
        };
        Ok(hir::Region {
            nodes: std::mem::take(&mut self.nodes),
            terminator,
            source: Some(source(self.sources, node.span())),
        })
    }

    fn emit_expr(&mut self, expression: Expr<'_>) -> Result<NodeId, Error> {
        let id = self.expression(expression.span())?;
        let ty = self
            .typing
            .expression_types()
            .get(&id)
            .ok_or(Error::MissingFact {
                span: expression.span(),
                fact: "expression type",
            })?;
        let ty = self.types.lower(ty)?;
        let kind = match expression {
            Expr::Unit(_) => hir::NodeKind::Unit,
            Expr::Bool(value) => hir::NodeKind::Bool(value.get()),
            Expr::Int(value) => hir::NodeKind::Int(value.get()),
            Expr::Str(value) => hir::NodeKind::String(value.get()),
            Expr::Parenthesized(parenthesized) => return self.emit_expr(parenthesized.expr()),
            Expr::Ident(name) => {
                let symbol = self.symbol(name.span())?;
                if let Some(local) = self.local_ids.get(&symbol) {
                    hir::NodeKind::Load(hir::Place::Local(*local))
                } else {
                    let canonical = self
                        .report
                        .source()
                        .resolution()
                        .symbol_table()
                        .canonical(symbol);
                    let function = self
                        .report
                        .source()
                        .resolution()
                        .symbol_table()
                        .function_id(canonical)
                        .and_then(|function| self.function_ids.get(&function).copied())
                        .ok_or(Error::Unsupported {
                            span: name.span(),
                            construct: "non-local value reference",
                        })?;
                    hir::NodeKind::Closure {
                        function,
                        captures: eco_vec![],
                    }
                }
            }
            Expr::FuncCall(call) => return self.emit_call(call, id, ty),
            Expr::FieldAccess(access) => {
                let place = self.emit_field_place(access, ty)?;
                hir::NodeKind::Load(place)
            }
            Expr::ClassLiteral(literal) => self.emit_class_literal(literal)?,
            Expr::Unary(unary) => return self.emit_unary(unary, id, ty),
            Expr::Binary(binary) => return self.emit_binary(binary, id, ty),
            Expr::Conditional(conditional) => {
                return self.emit_conditional(conditional, id, ty);
            }
            Expr::WhileLoop(loop_expression) => {
                return self.emit_while(loop_expression, id, ty);
            }
            Expr::Lambda(lambda) => return self.emit_lambda_value(lambda, id, ty),
            _ => {
                return Err(Error::Unsupported {
                    span: expression.span(),
                    construct: "expression form",
                });
            }
        };
        let value = self.push(ty, kind, expression.span());
        self.values.insert(id, value);
        Ok(value)
    }

    fn emit_class_literal(
        &mut self,
        literal: compose_syntax::ast::ClassLiteral<'_>,
    ) -> Result<hir::NodeKind, Error> {
        let mut fields = Vec::new();
        for field in literal.fields() {
            let value = self.emit_expr(field.value())?;
            let (_, layout) = self.field_layout(field.name().span())?;
            let slot = layout.slot.index();
            if fields.len() <= slot {
                fields.resize(slot + 1, None);
            }
            fields[slot] = Some(value);
        }
        let fields = fields
            .into_iter()
            .map(|field| {
                field.ok_or(Error::MissingFact {
                    span: literal.span(),
                    fact: "class literal field value",
                })
            })
            .collect::<Result<_, _>>()?;
        Ok(hir::NodeKind::AllocateClass { fields })
    }

    fn emit_unary(
        &mut self,
        unary: compose_syntax::ast::Unary<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let argument = self.emit_expr(unary.expr())?;
        let operation = match unary.op() {
            UnOp::Plus => {
                self.values.insert(expression, argument);
                return Ok(argument);
            }
            UnOp::Minus => crate::Intrinsic::IntNeg,
            UnOp::Bang => crate::Intrinsic::BoolNot,
            UnOp::Tilde | UnOp::Star => {
                return Err(Error::Unsupported {
                    span: unary.span(),
                    construct: "unary operator",
                });
            }
        };
        let value = self.push(
            result,
            hir::NodeKind::Intrinsic {
                operation,
                arguments: eco_vec![argument],
            },
            unary.span(),
        );
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_binary(
        &mut self,
        binary: compose_syntax::ast::Binary<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        if matches!(binary.op(), BinOp::And | BinOp::Or) {
            return self.emit_short_circuit(binary, expression, result);
        }
        let operation = match binary.op() {
            BinOp::Add => crate::Intrinsic::IntAdd,
            BinOp::Sub => crate::Intrinsic::IntSub,
            BinOp::Mul => crate::Intrinsic::IntMul,
            BinOp::Div => crate::Intrinsic::IntDiv,
            BinOp::Mod => crate::Intrinsic::IntRem,
            BinOp::And | BinOp::Or => unreachable!("handled before eager operands"),
            BinOp::Eq | BinOp::Neq => {
                return Err(Error::Unsupported {
                    span: binary.span(),
                    construct: "interface-dispatched equality",
                });
            }
            BinOp::Lt
            | BinOp::Lte
            | BinOp::Gt
            | BinOp::Gte
            | BinOp::BitAnd
            | BinOp::BitOr
            | BinOp::BitXor => {
                return Err(Error::Unsupported {
                    span: binary.span(),
                    construct: "binary operator",
                });
            }
        };
        let lhs = self.emit_expr(binary.lhs())?;
        let rhs = self.emit_expr(binary.rhs())?;
        let value = self.push(
            result,
            hir::NodeKind::Intrinsic {
                operation,
                arguments: eco_vec![lhs, rhs],
            },
            binary.span(),
        );
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_lambda_value(
        &mut self,
        lambda: compose_syntax::ast::Lambda<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let function = self
            .lambda_ids
            .get(&expression)
            .copied()
            .ok_or(Error::MissingFact {
                span: lambda.span(),
                fact: "lambda HIR identity",
            })?;
        let captures = self
            .typing
            .captures()
            .get(&expression)
            .into_iter()
            .flatten()
            .enumerate()
            .map(|(index, capture)| {
                let local =
                    self.local_ids
                        .get(&capture.source)
                        .copied()
                        .ok_or(Error::MissingFact {
                            span: lambda.span(),
                            fact: "enclosing capture local",
                        })?;
                let capture_ty = self.types.lower(&capture.ty)?;
                let value = self.push(
                    capture_ty,
                    hir::NodeKind::Load(hir::Place::Local(local)),
                    lambda.span(),
                );
                Ok(hir::ClosureCapture {
                    local: LocalId::from_index(index),
                    value,
                })
            })
            .collect::<Result<_, Error>>()?;
        let value = self.push(
            result,
            hir::NodeKind::Closure { function, captures },
            lambda.span(),
        );
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_while(
        &mut self,
        loop_expression: compose_syntax::ast::WhileLoop<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let loop_region = self.isolated(|emitter| {
            let condition = emitter.emit_expr(loop_expression.condition().expr())?;
            let then_region = emitter.emit_loop_block(loop_expression.body())?;
            let else_region = emitter.emit_break_region(loop_expression.span());
            let never = emitter.types.lower(&compose_types::Type::Never)?;
            emitter.push(
                never,
                hir::NodeKind::If {
                    condition,
                    then_region,
                    else_region,
                },
                loop_expression.span(),
            );
            Ok(hir::Region {
                nodes: std::mem::take(&mut emitter.nodes),
                terminator: hir::Terminator::Unreachable,
                source: Some(source(emitter.sources, loop_expression.span())),
            })
        })?;
        let body = self.add_region(loop_region);
        let value = self.push(result, hir::NodeKind::Loop { body }, loop_expression.span());
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_conditional(
        &mut self,
        conditional: compose_syntax::ast::Conditional<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let mut branches = vec![(conditional.condition(), conditional.consequent())];
        branches.extend(
            conditional
                .cond_alternates()
                .map(|alternate| (alternate.condition(), alternate.consequent())),
        );
        let value = self.emit_conditional_chain(
            &branches,
            conditional
                .cond_else()
                .map(compose_syntax::ast::ConditionalElse::consequent),
            result,
            conditional.span(),
        )?;
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_conditional_chain(
        &mut self,
        branches: &[(Condition<'_>, CodeBlock<'_>)],
        otherwise: Option<CodeBlock<'_>>,
        result: TypeId,
        span: Span,
    ) -> Result<NodeId, Error> {
        let Some(((condition, consequent), remaining)) = branches.split_first() else {
            return Err(Error::MissingFact {
                span,
                fact: "conditional branch",
            });
        };
        let condition = self.emit_expr(condition.expr())?;
        let then_region = self.emit_value_block(*consequent)?;
        let else_region = if remaining.is_empty() {
            match otherwise {
                Some(block) => self.emit_value_block(block)?,
                None => self.emit_unit_region(span)?,
            }
        } else {
            self.emit_conditional_region(remaining, otherwise, result, span)?
        };
        Ok(self.push(
            result,
            hir::NodeKind::If {
                condition,
                then_region,
                else_region,
            },
            span,
        ))
    }

    fn emit_conditional_region(
        &mut self,
        branches: &[(Condition<'_>, CodeBlock<'_>)],
        otherwise: Option<CodeBlock<'_>>,
        result: TypeId,
        span: Span,
    ) -> Result<RegionId, Error> {
        let region = self.isolated(|emitter| {
            let value = emitter.emit_conditional_chain(branches, otherwise, result, span)?;
            Ok(hir::Region {
                nodes: std::mem::take(&mut emitter.nodes),
                terminator: hir::Terminator::Yield(value),
                source: Some(source(emitter.sources, span)),
            })
        })?;
        Ok(self.add_region(region))
    }

    fn emit_short_circuit(
        &mut self,
        binary: compose_syntax::ast::Binary<'_>,
        expression: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let condition = self.emit_expr(binary.lhs())?;
        let rhs = self.emit_value_expression(binary.rhs())?;
        let constant = self.emit_bool_region(binary.op() == BinOp::Or, binary.span())?;
        let (then_region, else_region) = match binary.op() {
            BinOp::And => (rhs, constant),
            BinOp::Or => (constant, rhs),
            _ => unreachable!("short-circuit helper only accepts boolean operators"),
        };
        let value = self.push(
            result,
            hir::NodeKind::If {
                condition,
                then_region,
                else_region,
            },
            binary.span(),
        );
        self.values.insert(expression, value);
        Ok(value)
    }

    fn emit_value_block(&mut self, block: CodeBlock<'_>) -> Result<RegionId, Error> {
        let region =
            self.isolated(|emitter| emitter.emit_block(block.to_untyped(), RegionExit::Yield))?;
        Ok(self.add_region(region))
    }

    fn emit_loop_block(&mut self, block: CodeBlock<'_>) -> Result<RegionId, Error> {
        let region =
            self.isolated(|emitter| emitter.emit_block(block.to_untyped(), RegionExit::Continue))?;
        Ok(self.add_region(region))
    }

    fn emit_break_region(&mut self, span: Span) -> RegionId {
        let region = hir::Region {
            nodes: eco_vec![],
            terminator: hir::Terminator::Break(None),
            source: Some(source(self.sources, span)),
        };
        self.add_region(region)
    }

    fn emit_value_expression(&mut self, expression: Expr<'_>) -> Result<RegionId, Error> {
        let region = self.isolated(|emitter| {
            let value = emitter.emit_expr(expression)?;
            Ok(hir::Region {
                nodes: std::mem::take(&mut emitter.nodes),
                terminator: hir::Terminator::Yield(value),
                source: Some(source(emitter.sources, expression.span())),
            })
        })?;
        Ok(self.add_region(region))
    }

    fn emit_unit_region(&mut self, span: Span) -> Result<RegionId, Error> {
        let unit = self.types.lower(&compose_types::Type::Unit)?;
        self.emit_literal_region(unit, hir::NodeKind::Unit, span)
    }

    fn emit_bool_region(&mut self, value: bool, span: Span) -> Result<RegionId, Error> {
        let boolean = self.types.lower(&compose_types::Type::Bool)?;
        self.emit_literal_region(boolean, hir::NodeKind::Bool(value), span)
    }

    fn emit_literal_region(
        &mut self,
        ty: TypeId,
        kind: hir::NodeKind,
        span: Span,
    ) -> Result<RegionId, Error> {
        let region = self.isolated(|emitter| {
            let value = emitter.push(ty, kind, span);
            Ok(hir::Region {
                nodes: std::mem::take(&mut emitter.nodes),
                terminator: hir::Terminator::Yield(value),
                source: Some(source(emitter.sources, span)),
            })
        })?;
        Ok(self.add_region(region))
    }

    fn isolated<T>(
        &mut self,
        emit: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        // Node identities are region-local. A child may still address function
        // locals, but it must not reuse a parent's expression-to-node entries.
        let parent_nodes = std::mem::take(&mut self.nodes);
        let parent_values = std::mem::take(&mut self.values);
        let result = emit(self);
        self.nodes = parent_nodes;
        self.values = parent_values;
        result
    }

    fn add_region(&mut self, region: hir::Region) -> RegionId {
        let id = RegionId::from_index(self.regions.len());
        self.regions.push(region);
        id
    }

    fn emit_store_place(&mut self, expression: Expr<'_>) -> Result<hir::Place, Error> {
        let id = self.expression(expression.span())?;
        if self.typing.place_capabilities().get(&id) != Some(&PlaceCapability::Mutable) {
            return Err(Error::MissingFact {
                span: expression.span(),
                fact: "mutable assignment place",
            });
        }
        match expression {
            Expr::Ident(name) => {
                let symbol = self.symbol(name.span())?;
                self.local_ids
                    .get(&symbol)
                    .copied()
                    .map(hir::Place::Local)
                    .ok_or(Error::MissingFact {
                        span: name.span(),
                        fact: "assignment local",
                    })
            }
            Expr::FieldAccess(access) => {
                let ty = self
                    .typing
                    .expression_types()
                    .get(&id)
                    .ok_or(Error::MissingFact {
                        span: expression.span(),
                        fact: "assignment field type",
                    })?;
                let ty = self.types.lower(ty)?;
                self.emit_field_place(access, ty)
            }
            _ => Err(Error::Unsupported {
                span: expression.span(),
                construct: "assignment place form",
            }),
        }
    }

    fn emit_field_place(
        &mut self,
        access: compose_syntax::ast::FieldAccess<'_>,
        ty: TypeId,
    ) -> Result<hir::Place, Error> {
        let receiver = self.emit_expr(access.target())?;
        let (_, field) = self.field_layout(access.field().span())?;
        Ok(hir::Place::Field {
            receiver,
            field: field.slot,
            ty,
        })
    }

    fn field_layout(
        &self,
        span: Span,
    ) -> Result<
        (
            &compose_types::ClassLayout,
            &compose_types::ClassFieldLayout,
        ),
        Error,
    > {
        let expression = self.expression(span)?;
        let symbol = self
            .report
            .expressions()
            .members()
            .get(&expression)
            .copied()
            .or_else(|| {
                self.report
                    .source()
                    .resolution()
                    .expr_to_symbol()
                    .get(&expression)
                    .copied()
            })
            .ok_or(Error::MissingFact {
                span,
                fact: "resolved field symbol",
            })?;
        let canonical = self
            .report
            .source()
            .resolution()
            .symbol_table()
            .canonical(symbol);
        let field = self
            .report
            .source()
            .resolution()
            .symbol_table()
            .field_id(canonical)
            .unwrap_or_else(|| FieldId::from_symbol(canonical));
        self.report.field_layout(field).ok_or(Error::MissingFact {
            span,
            fact: "class field layout",
        })
    }

    fn emit_call(
        &mut self,
        call: compose_syntax::ast::FuncCall<'_>,
        call_id: ExprId,
        result: TypeId,
    ) -> Result<NodeId, Error> {
        let checked = self.checked.call(call_id).expect("normalized checked call");
        let selected = checked.target();
        let target = match selected {
            compose_types::CheckedCallTarget::Declaration(function) => {
                if let Some(source) = self.function_ids.get(&function) {
                    hir::CallTarget::Function(*source)
                } else {
                    hir::CallTarget::External {
                        declaration: self.externals.select(function, self.report, self.types)?,
                    }
                }
            }
            compose_types::CheckedCallTarget::Indirect => {
                hir::CallTarget::Indirect(self.emit_expr(call.callee())?)
            }
        };
        let receiver = if let Some(receiver_id) = checked.normalized().receiver {
            let Expr::FieldAccess(access) = call.callee() else {
                unreachable!("checked method syntax");
            };
            assert_eq!(self.expression(access.target().span())?, receiver_id);
            Some(self.emit_expr(access.target())?)
        } else {
            None
        };
        self.emit_authored_call_arguments(call)?;
        let mut arguments = self.normalized_call_arguments(call_id, call.span())?;
        if let Some(receiver) = receiver {
            arguments.insert(0, hir::CallArgument::Value(receiver));
        }
        let type_arguments = checked
            .type_arguments()
            .iter()
            .map(|ty| self.types.lower(ty))
            .collect::<Result<Vec<_>, _>>()?
            .into();
        if !checked.evidence().is_empty() {
            return Err(Error::Unsupported {
                span: call.span(),
                construct: "call implementation evidence",
            });
        }
        let value = self.push(
            result,
            hir::NodeKind::Call {
                target,
                type_arguments,
                arguments,
                evidence: eco_vec![],
            },
            call.span(),
        );
        self.values.insert(call_id, value);
        Ok(value)
    }

    /// Emits authored arguments in source evaluation order for later normalization.
    fn emit_authored_call_arguments(
        &mut self,
        call: compose_syntax::ast::FuncCall<'_>,
    ) -> Result<(), Error> {
        for argument in call.args().items() {
            let expression = match argument {
                Arg::Pos(expression) => expression,
                Arg::Named(named) => named.expr(),
            };
            let expression_id = self.expression(expression.span())?;
            let value = self.emit_expr(expression)?;
            self.values.insert(expression_id, value);
        }
        Ok(())
    }

    /// Projects emitted argument values into the checker's normalized parameter order.
    fn normalized_call_arguments(
        &self,
        call_id: ExprId,
        span: Span,
    ) -> Result<EcoVec<hir::CallArgument>, Error> {
        let normalized =
            self.typing
                .normalized_calls()
                .get(&call_id)
                .ok_or(Error::MissingFact {
                    span,
                    fact: "normalized call arguments",
                })?;
        let arguments = normalized
            .arguments
            .iter()
            .map(|argument| match argument {
                NormalizedArgument::Explicit(expression) => self
                    .values
                    .get(expression)
                    .copied()
                    .map(hir::CallArgument::Value)
                    .ok_or(Error::MissingFact {
                        span,
                        fact: "emitted explicit argument",
                    }),
                NormalizedArgument::Variadic(expressions) => expressions
                    .iter()
                    .map(|expression| {
                        self.values
                            .get(expression)
                            .copied()
                            .ok_or(Error::MissingFact {
                                span,
                                fact: "emitted variadic argument",
                            })
                    })
                    .collect::<Result<Vec<_>, _>>()
                    .map(|values| hir::CallArgument::Variadic(values.into())),
                NormalizedArgument::Default => Ok(hir::CallArgument::Default),
            })
            .collect::<Result<Vec<_>, _>>()?;
        Ok(arguments.into())
    }

    fn add_local(
        &mut self,
        symbol: SymbolId,
        name: Option<EcoString>,
        ty: TypeId,
        mutable: bool,
        span: Span,
    ) -> LocalId {
        let local = LocalId::from_index(self.locals.len());
        self.locals.push(hir::Local {
            name,
            ty,
            mutable,
            source: Some(source(self.sources, span)),
        });
        self.local_ids.insert(symbol, local);
        local
    }

    fn push(&mut self, ty: TypeId, kind: hir::NodeKind, span: Span) -> NodeId {
        let node = NodeId::from_index(self.nodes.len());
        self.nodes.push(hir::Node {
            ty,
            kind,
            source: Some(source(self.sources, span)),
        });
        node
    }

    fn expression(&self, span: Span) -> Result<ExprId, Error> {
        self.report
            .source()
            .expression_ids()
            .get_expr_id(span)
            .ok_or(Error::MissingFact {
                span,
                fact: "expression identity",
            })
    }

    fn symbol(&self, span: Span) -> Result<SymbolId, Error> {
        let expression = self.expression(span)?;
        self.report
            .source()
            .resolution()
            .expr_to_symbol()
            .get(&expression)
            .copied()
            .ok_or(Error::MissingFact {
                span,
                fact: "resolved symbol",
            })
    }
}

fn source(sources: &mut crate::source_map::SourceMap, span: Span) -> SourceId {
    sources.push(SourceOrigin {
        file: span.id().map_or_else(
            || "<detached>".into(),
            |id| id.path().0.to_string_lossy().into_owned().into(),
        ),
        range: span.range(),
    })
}

const fn lower_mode(mode: compose_typeinfo::ParameterMode) -> crate::ParameterMode {
    match mode {
        compose_typeinfo::ParameterMode::Positional => crate::ParameterMode::Positional,
        compose_typeinfo::ParameterMode::Variadic => crate::ParameterMode::Variadic,
        compose_typeinfo::ParameterMode::OptionalNamed => crate::ParameterMode::OptionalNamed,
    }
}
