//! Source-ordered lowering into the AST-independent equality solver.
use crate::check::Checker;
use crate::{
    Argument, Completion, Origin, OriginKind, Ty, TypeRequirement, TypeResolver, TypingResult,
};
use compose_error_codes::E0004_MUTATE_IMMUTABLE_VARIABLE;
use compose_library::SourceDiagnostic;
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::ast::{
    Arg, AssignOp, AstNode, BinOp, CodeBlock, Condition, Conditional, Expr, FnItem, FuncCall,
    Ident, LetBinding, ParamKind, Pattern, Statement, UnOp, body_is_malformed, code_statements,
};
use compose_syntax::{Label, Span, SyntaxNode};
use std::collections::{BTreeMap, BTreeSet};

/// Capability of an expression independently of its inferred type.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Access {
    Mutable,
    ReadOnly,
    Unavailable,
}

/// A binding retains completion, access mode, and any local assignment trace.
struct Binding {
    value: Completion,
    mutable: bool,
    immutable_local: Option<ImmutableLocal>,
}

/// Source trace needed to explain a later write to an immutable local.
struct ImmutableLocal {
    declaration: Span,
    first_assignment: Option<Span>,
    uninitialized: bool,
}
/// One module/function body. Resolved symbols provide scope identity; this map
/// intentionally contains no enclosing function's locals.
struct Body<'a, 'b> {
    file: &'a mut Checker<'b>,
    solver: TypeResolver,
    bindings: BTreeMap<SymbolId, Binding>,
    /// Own rigid generic binders, also used to validate local annotations.
    generics: BTreeSet<SymbolId>,
    /// Expected function result; None denotes the executable module body.
    result: Option<Ty>,
    /// The declaration which supplies the expected result, retained for explanations.
    result_requirement: Option<TypeRequirement>,
}
impl<'a, 'b> Body<'a, 'b> {
    fn new(file: &'a mut Checker<'b>) -> Self {
        Self {
            file,
            solver: TypeResolver::new(),
            bindings: BTreeMap::new(),
            generics: BTreeSet::new(),
            result: None,
            result_requirement: None,
        }
    }
    fn error(&mut self, span: Span, message: &str) -> Ty {
        let cause = self.file.error(span, message);
        self.solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition))
    }
    fn block(&mut self, node: &SyntaxNode) -> Completion {
        let mut result = Completion::Value(Ty::Unit);
        for entry in code_statements(node) {
            let value = self.statement(entry.statement);
            if matches!(result, Completion::Value(_)) {
                result = if entry.discarded && matches!(value, Completion::Value(_)) {
                    Completion::Value(Ty::Unit)
                } else {
                    value
                };
            }
        }
        self.solver
            .record_completion(self.file.id(node.span()), result.clone());
        result
    }
    fn bind(&mut self, name: Ident<'_>, value: Completion, mutable: bool) {
        self.bind_with_trace(name, value, mutable, None);
    }
    fn bind_local(
        &mut self,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
        uninitialized: bool,
    ) {
        let immutable_local = (!mutable).then_some(ImmutableLocal {
            declaration: name.span(),
            first_assignment: None,
            uninitialized,
        });
        self.bind_with_trace(name, value, mutable, immutable_local);
    }
    fn bind_with_trace(
        &mut self,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
        immutable_local: Option<ImmutableLocal>,
    ) {
        if let Some(id) = self.file.symbol(name.span()) {
            if let Completion::Value(ty) = &value {
                self.solver.bind_symbol(id, ty.clone());
            }
            self.solver
                .record_completion(self.file.id(name.span()), value.clone());
            self.bindings.insert(
                id,
                Binding {
                    value,
                    mutable,
                    immutable_local,
                },
            );
        }
    }
    fn let_binding(&mut self, binding: LetBinding<'_>) -> Completion {
        let initial_value = binding.initial_value();
        let uninitialized = initial_value.is_none();
        let annotation = binding.type_annotation().map(|ty| {
            let declared = self.file.annotation(ty, &self.generics);
            let lowered = declared.lower(
                &mut self.solver,
                &self.file.origin(ty.span(), OriginKind::Annotation),
                &BTreeMap::new(),
            );
            (
                lowered,
                ty.span(),
                TypeRequirement {
                    span: ty.annotation_span(),
                    ty: declared,
                },
            )
        });
        let value = match initial_value {
            Some(expr) => self.expr(expr),
            None => Completion::Value(self.error(
                binding.span(),
                "uninitialized locals are not supported by static checking",
            )),
        };
        let Pattern::Single(Expr::Ident(name)) = binding.pattern() else {
            let unavailable = self.error(
                binding.pattern().span(),
                "only simple local bindings are supported",
            );
            for name in binding.pattern().bindings() {
                self.bind_local(
                    name,
                    Completion::Value(unavailable.clone()),
                    binding.is_mut(),
                    uninitialized,
                );
            }
            return if matches!(value, Completion::NoNormalValue) {
                value
            } else {
                Completion::Value(Ty::Unit)
            };
        };
        let Completion::Value(actual) = value else {
            self.bind_local(name, Completion::NoNormalValue, binding.is_mut(), uninitialized);
            return Completion::NoNormalValue;
        };
        let can_annotate = annotation.is_none();
        let ty = if let Some((expected, annotation_span, requirement)) = annotation {
            let span = binding
                .initial_value()
                .map_or_else(|| binding.span(), |expr| expr.span());
            self.solver.equal(
                &expected,
                &actual,
                self.file
                    .origin(span, OriginKind::Annotation)
                    .with_requirement(requirement.clone()),
            );
            self.solver.declared(
                expected,
                Origin::new(
                    self.file.id(annotation_span),
                    requirement.span,
                    OriginKind::Declaration,
                )
                .with_requirement(requirement),
            )
        } else {
            // A source local owns an inference slot. Binding it to already known
            // information reuses that fact's establishment, including aliases.
            let span = binding
                .initial_value()
                .map_or_else(|| binding.span(), |expr| expr.span());
            let origin = self.file.origin(span, OriginKind::Definition);
            let local = self.solver.fresh(origin.clone());
            self.solver.equal(&local, &actual, origin);
            local
        };
        if can_annotate {
            self.solver.record_annotation_site(
                crate::AnnotationSite {
                    name: name.as_str().to_owned(),
                    name_span: name.span(),
                    declaration_span: binding.span(),
                },
                ty.clone(),
            );
        }
        self.bind_local(name, Completion::Value(ty), binding.is_mut(), uninitialized);
        Completion::Value(Ty::Unit)
    }
    fn return_origin(&self, expression: Option<Expr<'_>>, fallback: Span) -> Origin {
        let mut origin = self.file.origin(
            expression.map_or(fallback, |expr| expr.span()),
            OriginKind::Return,
        );
        origin.requirement.clone_from(&self.result_requirement);
        if let Some(Expr::Ident(name)) = expression
            && let Some(symbol) = self.file.symbol(name.span())
        {
            origin = origin.with_subject(symbol, name.as_str());
        }
        origin
    }
    fn statement(&mut self, statement: Statement<'_>) -> Completion {
        match statement {
            Statement::Expr(expr) => self.expr(expr),
            Statement::Let(binding) => self.let_binding(binding),
            Statement::Assign(assign) => {
                let lhs = self.expr(assign.lhs());
                let rhs = self.expr(assign.rhs());
                self.check_assignment(assign.lhs(), assign.lhs().span());
                if let (Completion::Value(expected), Completion::Value(actual)) = (lhs, rhs) {
                    if assign.op() == AssignOp::Assign {
                        self.solver.equal(
                            &expected,
                            &actual,
                            self.file
                                .origin(assign.rhs().span(), OriginKind::Assignment),
                        );
                    } else {
                        self.solver.equal(
                            &Ty::Int,
                            &expected,
                            self.file
                                .origin(assign.lhs().span(), OriginKind::Assignment),
                        );
                        self.solver.equal(
                            &Ty::Int,
                            &actual,
                            self.file
                                .origin(assign.rhs().span(), OriginKind::Assignment),
                        );
                    }
                    Completion::Value(Ty::Unit)
                } else {
                    Completion::NoNormalValue
                }
            }
            Statement::Return(ret) => {
                let value = ret
                    .value()
                    .map_or(Completion::Value(Ty::Unit), |expr| self.expr(expr));
                if let Some(expected) = &self.result {
                    if let Completion::Value(actual) = value {
                        self.solver.equal(
                            expected,
                            &actual,
                            self.return_origin(ret.value(), ret.span()),
                        );
                    }
                } else {
                    self.file
                        .error(ret.span(), "return is only valid inside a function");
                }
                Completion::NoNormalValue
            }
            _ => Completion::Value(
                self.error(statement.span(), "unsupported statement in static checking"),
            ),
        }
    }
    fn access(&self, expr: Expr<'_>) -> Access {
        match expr {
            Expr::Ident(name) => {
                let Some(symbol) = self.file.symbol(name.span()) else {
                    return Access::Unavailable;
                };
                if let Some(binding) = self.bindings.get(&symbol) {
                    if binding.mutable {
                        Access::Mutable
                    } else {
                        Access::ReadOnly
                    }
                } else if self.file.signatures.contains_key(&symbol) {
                    Access::ReadOnly
                } else {
                    Access::Unavailable
                }
            }
            Expr::Parenthesized(par) => self.access(par.expr()),
            _ => Access::Mutable,
        }
    }
    fn place_symbol(&self, expr: Expr<'_>) -> Option<SymbolId> {
        match expr {
            Expr::Ident(name) => self.file.symbol(name.span()),
            Expr::Parenthesized(paren) => self.place_symbol(paren.expr()),
            _ => None,
        }
    }
    fn check_assignment(&mut self, lhs: Expr<'_>, assignment_span: Span) {
        if !is_place(lhs) {
            self.file
                .error(lhs.span(), "assignment requires a mutable local binding");
            return;
        }

        let immutable_local = if let Some(symbol) = self.place_symbol(lhs) {
            if let Some(binding) = self.bindings.get_mut(&symbol) {
                if binding.mutable {
                    return;
                }
                if let Some(local) = binding.immutable_local.as_mut() {
                    if local.uninitialized && local.first_assignment.is_none() {
                        local.first_assignment = Some(assignment_span);
                        return;
                    }
                    Some((local.declaration, local.first_assignment))
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        };

        if let Some((declaration, first_assignment)) = immutable_local {
            self.file.errors.push(immutable_assignment_diagnostic(
                assignment_span,
                declaration,
                first_assignment,
            ));
        } else if self.access(lhs) == Access::ReadOnly {
            self.file
                .error(lhs.span(), "assignment requires a mutable local binding");
        }
    }
    fn builtin(&mut self, symbol: SymbolId, span: Span) -> Ty {
        self.file.members.insert(self.file.id(span), symbol);
        self.file.signatures[&symbol].instantiate(
            &mut self.solver,
            &self.file.origin(span, OriginKind::Definition),
        )
    }
    fn callee(&mut self, expr: Expr<'_>, call_span: Span) -> Completion {
        if let Expr::FieldAccess(access) = expr
            && access.field().as_str() == "push"
        {
            let Completion::Value(receiver) = self.expr(access.target()) else {
                return Completion::NoNormalValue;
            };
            if self.access(access.target()) == Access::ReadOnly {
                self.file
                    .error(access.target().span(), "push requires a mutable receiver");
            }
            let Ty::Fn(parameters, result) = self.builtin(self.file.builtins.push, access.span())
            else {
                unreachable!("builtin function signature");
            };
            // The first positional parameter of a method is its receiver.
            let mut parameters = parameters.into_iter();
            let expected = parameters.next().expect("builtin receiver parameter");
            self.solver.equal(
                &expected,
                &receiver,
                self.file
                    .origin(access.target().span(), OriginKind::Argument { index: 0 }),
            );
            let ty = Ty::Fn(parameters.collect(), result);
            self.solver
                .record_expression(self.file.id(access.span()), ty.clone());
            return Completion::Value(ty);
        }
        if let Expr::PathAccess(path) = expr
            && path.member().as_str() == "new"
            && self.file.symbol(path.target().span()) == Some(self.file.builtins.vec)
        {
            let ty = self.builtin(self.file.builtins.new, call_span);
            self.file
                .members
                .insert(self.file.id(path.span()), self.file.builtins.new);
            self.solver
                .record_expression(self.file.id(path.span()), ty.clone());
            return Completion::Value(ty);
        }
        self.expr(expr)
    }
    fn expr(&mut self, expr: Expr<'_>) -> Completion {
        let value = self.expr_inner(expr);
        self.solver
            .record_completion(self.file.id(expr.span()), value.clone());
        value
    }
    fn branch(
        &mut self,
        block: CodeBlock<'_>,
        origin: crate::Origin,
        reachable: bool,
        joined: &mut Option<Ty>,
    ) -> bool {
        let value = self.block(block.to_untyped());
        if let Completion::Value(actual) = value
            && reachable
        {
            let expected = joined.get_or_insert_with(|| self.solver.fresh(origin.clone()));
            self.solver.equal(expected, &actual, origin);
            true
        } else {
            false
        }
    }
    fn conditional(&mut self, cond: Conditional<'_>) -> Completion {
        let mut reachable = self.condition(cond.condition());
        let implicit_else = cond.cond_else().is_none();
        let mut joined = implicit_else.then_some(Ty::Unit);
        let id = self.file.id(cond.span());
        let branch_origin = |block: CodeBlock<'_>, index| {
            (
                result_span(block.to_untyped()),
                OriginKind::BranchResult {
                    conditional: id,
                    index,
                    implicit_else,
                },
            )
        };
        let (span, kind) = branch_origin(cond.consequent(), 0);
        let mut completes = self.branch(
            cond.consequent(),
            self.file.origin(span, kind),
            reachable,
            &mut joined,
        );
        let mut index = 1;
        for alt in cond.cond_alternates() {
            // Still check unreachable syntax, but only paths which can produce
            // a value participate in the containing expression's completion.
            let condition_completes = self.condition(alt.condition());
            reachable &= condition_completes;
            let (span, kind) = branch_origin(alt.consequent(), index);
            completes |= self.branch(
                alt.consequent(),
                self.file.origin(span, kind),
                reachable,
                &mut joined,
            );
            index += 1;
        }
        if let Some(alt) = cond.cond_else() {
            let (span, kind) = branch_origin(alt.consequent(), index);
            completes |= self.branch(
                alt.consequent(),
                self.file.origin(span, kind),
                reachable,
                &mut joined,
            );
        } else {
            completes |= reachable;
        }
        if completes {
            Completion::Value(joined.expect("a completing branch establishes a type"))
        } else {
            Completion::NoNormalValue
        }
    }
    fn condition(&mut self, condition: Condition<'_>) -> bool {
        if let Completion::Value(actual) = self.expr(condition.expr()) {
            self.solver.equal(
                &Ty::Bool,
                &actual,
                self.file
                    .origin(condition.expr().span(), OriginKind::Condition),
            );
            true
        } else {
            false
        }
    }
    fn call(&mut self, call: FuncCall<'_>) -> Completion {
        let call_site = match call.callee() {
            Expr::FieldAccess(access) => crate::CallSite {
                callee: access.field().span(),
                kind: crate::CallableKind::Method,
            },
            callee => crate::CallSite {
                callee: callee.span(),
                kind: crate::CallableKind::Function,
            },
        };
        let ty = {
            let callee = self.callee(call.callee(), call.span());
            let mut arguments = Vec::new();
            let mut complete = true;
            for (index, arg) in call.args().items().enumerate() {
                let value = match arg {
                    Arg::Pos(expr) => self.expr(expr),
                    Arg::Named(named) => {
                        self.expr(named.expr());
                        Completion::Value(
                            self.error(arg.span(), "named arguments are not supported"),
                        )
                    }
                };
                if let Completion::Value(ty) = value {
                    arguments.push(Argument {
                        ty,
                        origin: self.file.origin(arg.span(), OriginKind::Argument { index }),
                    });
                } else {
                    complete = false;
                }
            }
            if let Completion::Value(callee) = callee {
                if complete {
                    self.solver.call(
                        &callee,
                        &arguments,
                        &self
                            .file
                            .origin(call.span(), OriginKind::Call)
                            .with_call_site(call_site),
                    )
                } else {
                    return Completion::NoNormalValue;
                }
            } else {
                return Completion::NoNormalValue;
            }
        };
        Completion::Value(ty)
    }
    fn expr_inner(&mut self, expr: Expr<'_>) -> Completion {
        let span = expr.span();
        let origin = self.file.origin(span, OriginKind::Definition);
        let ty = match expr {
            Expr::Unary(unary) => {
                let value = self.expr(unary.expr());
                let expected = match unary.op() {
                    UnOp::Plus | UnOp::Minus => Ty::Int,
                    UnOp::Bang => Ty::Bool,
                    _ => return Completion::Value(self.error(span, "unsupported unary operator")),
                };
                let Completion::Value(actual) = value else {
                    return Completion::NoNormalValue;
                };
                self.solver.equal(
                    &expected,
                    &actual,
                    self.file
                        .origin(unary.expr().span(), OriginKind::Argument { index: 0 }),
                );
                expected
            }
            Expr::Binary(binary) => {
                let lhs = self.expr(binary.lhs());
                let rhs = self.expr(binary.rhs());
                let expected = match binary.op() {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod => Ty::Int,
                    BinOp::And | BinOp::Or => Ty::Bool,
                    _ => return Completion::Value(self.error(span, "unsupported binary operator")),
                };
                let Completion::Value(lhs) = lhs else {
                    return Completion::NoNormalValue;
                };
                self.solver.equal(
                    &expected,
                    &lhs,
                    self.file
                        .origin(binary.lhs().span(), OriginKind::Argument { index: 0 }),
                );
                if let Completion::Value(rhs) = rhs {
                    self.solver.equal(
                        &expected,
                        &rhs,
                        self.file
                            .origin(binary.rhs().span(), OriginKind::Argument { index: 1 }),
                    );
                } else if !matches!(binary.op(), BinOp::And | BinOp::Or) {
                    return Completion::NoNormalValue;
                }
                expected
            }
            Expr::Conditional(cond) => return self.conditional(cond),
            Expr::Int(_) => Ty::Int,
            Expr::Bool(_) => Ty::Bool,
            Expr::Unit(_) => Ty::Unit,
            Expr::Parenthesized(par) => return self.expr(par.expr()),
            Expr::CodeBlock(block) => return self.block(block.to_untyped()),
            Expr::Ident(name) => {
                if let Some(cause) = self.file.roots.get(&self.file.id(span)) {
                    self.solver.import_error(*cause, origin)
                } else if let Some(symbol) = self.file.symbol(name.span()) {
                    if let Some(binding) = self.bindings.get(&symbol) {
                        return binding.value.clone();
                    } else if let Some(signature) = self.file.signatures.get(&symbol) {
                        signature.instantiate(&mut self.solver, &origin)
                    } else {
                        self.error(span, "unsupported value or capture of an enclosing local")
                    }
                } else {
                    self.error(span, "unresolved value")
                }
            }
            Expr::PathAccess(path)
                if path.member().as_str() == "new"
                    && self.file.symbol(path.target().span()) == Some(self.file.builtins.vec) =>
            {
                self.builtin(self.file.builtins.new, span)
            }
            Expr::FuncCall(call) => return self.call(call),
            _ => self.error(span, "unsupported expression in static checking"),
        };
        Completion::Value(ty)
    }
}

pub(crate) fn check_module(
    file: &mut Checker<'_>,
    node: &SyntaxNode,
    bodies: &mut BTreeMap<ExprId, TypingResult>,
) {
    if body_is_malformed(node) {
        return;
    }
    let id = file.id(node.span());
    let mut body = Body::new(file);
    body.block(node);
    bodies.insert(id, body.solver.finish());
}

pub(crate) fn check_function(
    file: &mut Checker<'_>,
    item: FnItem<'_>,
    bodies: &mut BTreeMap<ExprId, TypingResult>,
) {
    let Some(name) = item.try_name() else {
        return;
    };
    let Some(symbol) = file.symbol(name.span()) else {
        return;
    };
    let Some(signature) = file.signatures.get(&symbol).cloned() else {
        return;
    };
    let Some(block) = item.try_body() else {
        return;
    };
    if body_is_malformed(block.to_untyped()) {
        return;
    }
    let id = file.id(item.span());
    let origin = file.origin(item.span(), OriginKind::Annotation);
    let mut body = Body::new(file);
    body.generics = signature.type_parameters.iter().copied().collect();
    let result = signature
        .result
        .lower(&mut body.solver, &origin, &BTreeMap::new());
    body.result = Some(result.clone());
    body.result_requirement = item.return_type().map(|annotation| TypeRequirement {
        span: annotation.annotation_span(),
        ty: signature.result.clone(),
    });

    for (param, ty) in item.params().children().zip(&signature.parameters) {
        let lowered = ty.lower(
            &mut body.solver,
            &body.file.origin(param.span(), OriginKind::Annotation),
            &BTreeMap::new(),
        );
        let ty = if let Some(annotation) = param.type_annotation() {
            body.solver.declared(
                lowered,
                Origin::new(
                    body.file.id(annotation.span()),
                    annotation.annotation_span(),
                    OriginKind::Declaration,
                )
                .with_requirement(TypeRequirement {
                    span: annotation.annotation_span(),
                    ty: ty.clone(),
                }),
            )
        } else {
            lowered
        };
        let names = match param.kind() {
            ParamKind::Pos(pattern) => pattern.bindings(),
            ParamKind::Named(named) => vec![named.name()],
        };
        for name in names {
            body.bind(name, Completion::Value(ty.clone()), param.is_mut());
        }
    }
    if let Completion::Value(actual) = body.block(block.to_untyped()) {
        body.solver.equal(
            &result,
            &actual,
            body.return_origin(result_expression(block.to_untyped()), block.span()),
        );
    }
    bodies.insert(id, body.solver.finish());
}

/// The actual returned expression owns an implicit return mismatch. An empty or
/// discarded tail produces Unit at the block itself.
fn result_expression(node: &SyntaxNode) -> Option<Expr<'_>> {
    code_statements(node)
        .last()
        .filter(|entry| !entry.discarded)
        .and_then(|entry| match entry.statement {
            Statement::Expr(expr) => Some(expr),
            _ => None,
        })
}
fn result_span(node: &SyntaxNode) -> Span {
    result_expression(node).map_or_else(|| node.span(), |expr| expr.span())
}

fn immutable_assignment_diagnostic(
    assignment: Span,
    declaration: Span,
    first_assignment: Option<Span>,
) -> SourceDiagnostic {
    let diagnostic = SourceDiagnostic::error(
        assignment,
        "cannot reassign to a variable declared as immutable",
    )
    .with_code(&E0004_MUTATE_IMMUTABLE_VARIABLE)
    .with_label(Label::secondary(
        declaration,
        "was defined as immutable here",
    ))
    .with_note("variables are immutable by default")
    .with_hint("make the variable mutable by writing `let mut`");

    if let Some(first_assignment) = first_assignment {
        diagnostic
            .with_label(Label::secondary(
                first_assignment,
                "first assignment occurred here",
            ))
            .with_label_message("cannot reassign an immutable variable")
    } else {
        diagnostic.with_label_message("is immutable")
    }
}

fn is_place(expr: Expr<'_>) -> bool {
    match expr {
        Expr::Ident(_) => true,
        Expr::Parenthesized(par) => is_place(par.expr()),
        _ => false,
    }
}
