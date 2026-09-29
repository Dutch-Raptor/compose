//! Source-ordered lowering into the AST-independent equality solver.
use crate::check::Checker;
use crate::declared::{InstantiateDeclaration, LowerDeclared};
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
    /// Initializer completion and type, including non-completing initializers.
    value: Completion,
    /// Whether assignments to this local binding are permitted.
    mutable: bool,
    /// Trace used to explain writes to an immutable local.
    immutable_local: Option<ImmutableLocal>,
}

/// Source trace needed to explain a later write to an immutable local.
struct ImmutableLocal {
    /// The local binding's declaration site.
    declaration: Span,
    /// The first write after a declaration without an initializer.
    first_assignment: Option<Span>,
    /// Whether this binding still permits its first assignment.
    uninitialized: bool,
}
/// One module/function body. Resolved symbols provide scope identity; this map
/// intentionally contains no enclosing function's locals.
struct Body<'a, 'b> {
    /// File-owned declarations and diagnostics; inference remains local.
    file: &'a mut Checker<'b>,
    /// Constraints and recovery state for this body.
    solver: TypeResolver,
    /// Locals keyed by resolved symbol identity.
    bindings: BTreeMap<SymbolId, Binding>,
    /// Own rigid generic binders, also used to validate local annotations.
    generics: BTreeSet<SymbolId>,
    /// Expected function result; None denotes the executable module body.
    result: Option<Ty>,
    /// Enclosing loops in this body only; function boundaries reset legality.
    loop_depth: usize,
    /// The declaration which supplies the expected result, retained for explanations.
    result_requirement: Option<TypeRequirement>,
}

impl<'a, 'b> Body<'a, 'b> {
    /// Start an isolated module or function body with no enclosing locals.
    fn new(file: &'a mut Checker<'b>) -> Self {
        Self {
            file,
            solver: TypeResolver::new(),
            bindings: BTreeMap::new(),
            generics: BTreeSet::new(),
            result: None,
            loop_depth: 0,
            result_requirement: None,
        }
    }

    /// Report one frontend failure and retain its cause in a recovery type.
    fn error(&mut self, span: Span, message: &str) -> Ty {
        let cause = self.file.error(span, message);
        self.solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition))
    }

    /// Check statements in source order, preserving typeable tails after an exit.
    fn block(&mut self, node: &SyntaxNode) -> Completion {
        let mut result = Completion::Value(Ty::Unit);
        let entries: Vec<_> = code_statements(node).into_iter().collect();
        let last = entries.len().saturating_sub(1);
        for (index, entry) in entries.into_iter().enumerate() {
            let value = self.statement(entry.statement);
            if result.completes_normally() {
                result = if entry.discarded {
                    if value.completes_normally() {
                        Completion::Value(Ty::Unit)
                    } else {
                        Completion::NoNormalValue
                    }
                } else {
                    value
                };
            } else if index == last && !entry.discarded {
                result = value
                    .type_for_check()
                    .cloned()
                    .map(Completion::UnreachableValue)
                    .unwrap_or(Completion::NoNormalValue);
            }
        }
        self.solver
            .record_completion(self.file.id(node.span()), result.clone());
        result
    }

    /// Record a resolved binding without an assignment trace.
    fn bind(&mut self, name: Ident<'_>, value: Completion, mutable: bool) {
        self.bind_with_trace(name, value, mutable, None);
    }

    /// Record a local binding together with its declaration for write diagnostics.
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

    /// Associate a resolved symbol with completion, access, and assignment state.
    fn bind_with_trace(
        &mut self,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
        immutable_local: Option<ImmutableLocal>,
    ) {
        if let Some(id) = self.file.symbol(name.span()) {
            if let Some(ty) = value.type_for_check() {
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

    /// Check initialization and annotation before exposing the local binding.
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
            return if value.completes_normally() {
                Completion::Value(Ty::Unit)
            } else {
                Completion::NoNormalValue
            };
        };
        let Some(actual) = value.type_for_check().cloned() else {
            self.bind_local(
                name,
                Completion::NoNormalValue,
                binding.is_mut(),
                uninitialized,
            );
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
        self.bind_local(
            name,
            if value.completes_normally() {
                Completion::Value(ty)
            } else {
                Completion::UnreachableValue(ty)
            },
            binding.is_mut(),
            uninitialized,
        );
        if value.completes_normally() {
            Completion::Value(Ty::Unit)
        } else {
            Completion::NoNormalValue
        }
    }

    /// Retain the return expression and declared result as diagnostic context.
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

    /// Lower a statement while tracking return, break, and continue completion.
    fn statement(&mut self, statement: Statement<'_>) -> Completion {
        match statement {
            Statement::Expr(expr) => self.expr(expr),
            Statement::Let(binding) => self.let_binding(binding),
            Statement::Assign(assign) => {
                let lhs = self.expr(assign.lhs());
                let rhs = self.expr(assign.rhs());
                self.check_assignment(assign.lhs(), assign.lhs().span());
                if let (Some(expected), Some(actual)) = (lhs.type_for_check(), rhs.type_for_check())
                {
                    if assign.op() == AssignOp::Assign {
                        self.solver.equal(
                            expected,
                            actual,
                            self.file
                                .origin(assign.rhs().span(), OriginKind::Assignment),
                        );
                    } else {
                        self.solver.equal(
                            &Ty::Int,
                            expected,
                            self.file
                                .origin(assign.lhs().span(), OriginKind::Assignment),
                        );
                        self.solver.equal(
                            &Ty::Int,
                            actual,
                            self.file
                                .origin(assign.rhs().span(), OriginKind::Assignment),
                        );
                    }
                    if lhs.completes_normally() && rhs.completes_normally() {
                        Completion::Value(Ty::Unit)
                    } else {
                        Completion::NoNormalValue
                    }
                } else {
                    Completion::NoNormalValue
                }
            }
            Statement::Return(ret) => {
                let value = ret
                    .value()
                    .map_or(Completion::Value(Ty::Unit), |expr| self.expr(expr));
                if let Some(expected) = &self.result {
                    if let Some(actual) = value.type_for_check() {
                        self.solver.equal(
                            expected,
                            actual,
                            self.return_origin(ret.value(), ret.span()),
                        );
                    }
                } else {
                    self.file
                        .error(ret.span(), "return is only valid inside a function");
                }
                Completion::NoNormalValue
            }
            Statement::Break(stop) => {
                if let Some(value) = stop.value() {
                    self.expr(value);
                    self.file
                        .error(stop.span(), "while and for do not support break values");
                }
                if self.loop_depth == 0 {
                    self.file
                        .error(stop.span(), "break is only valid inside a loop");
                }
                Completion::NoNormalValue
            }
            Statement::Continue(next) => {
                if self.loop_depth == 0 {
                    self.file
                        .error(next.span(), "continue is only valid inside a loop");
                }
                Completion::NoNormalValue
            }
            _ => Completion::Value(
                self.error(statement.span(), "unsupported statement in static checking"),
            ),
        }
    }

    /// Classify receiver access independently of type inference.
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

    /// Find the local symbol behind an assignable expression, when available.
    fn place_symbol(&self, expr: Expr<'_>) -> Option<SymbolId> {
        match expr {
            Expr::Ident(name) => self.file.symbol(name.span()),
            Expr::Parenthesized(paren) => self.place_symbol(paren.expr()),
            _ => None,
        }
    }

    /// Enforce local write capability and retain the first-assignment trace.
    fn check_assignment(&mut self, lhs: Expr<'_>, assignment_span: Span) {
        if matches!(lhs, Expr::FieldAccess(_)) {
            return;
        }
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

    /// Instantiate a library callable for this particular use.
    fn builtin(&mut self, symbol: SymbolId, span: Span) -> Ty {
        self.file.members.insert(self.file.id(span), symbol);
        self.file.signatures[&symbol].instantiate(
            &mut self.solver,
            &self.file.origin(span, OriginKind::Definition),
        )
    }

    /// Resolve member access and enforce receiver capability before calling.
    fn callee(&mut self, expr: Expr<'_>, call_span: Span) -> Completion {
        if let Expr::FieldAccess(access) = expr {
            let receiver_completion = self.expr(access.target());
            let Some(receiver) = receiver_completion.type_for_check().cloned() else {
                return Completion::NoNormalValue;
            };
            let receiver_completes = receiver_completion.completes_normally();
            let head = self.solver.head(&receiver);
            if matches!(head, Ty::Unknown(_)) {
                return if receiver_completes {
                    Completion::Value(head)
                } else {
                    Completion::UnreachableValue(head)
                };
            }
            let candidates: Vec<_> = self
                .file
                .library_members
                .iter()
                .filter(|m| {
                    m.name == access.field().as_str()
                        && m.receiver != compose_typeinfo::Receiver::Associated
                        && match (&m.owner, &head) {
                            (_, Ty::Var(_)) => true,
                            (crate::DeclaredType::App(a, _), Ty::App(b, _)) => a == b,
                            (crate::DeclaredType::Str, Ty::Str) => true,
                            (crate::DeclaredType::Int, Ty::Int) => true,
                            (crate::DeclaredType::Bool, Ty::Bool) => true,
                            _ => false,
                        }
                })
                .map(|m| (m.symbol, m.receiver))
                .collect();
            if candidates.len() != 1 {
                return Completion::Value(self.error(
                    access.span(),
                    "unknown or ambiguous method; annotate the receiver",
                ));
            }
            let (symbol, _) = candidates[0];
            let Ty::Fn(parameters, result) = self.builtin(symbol, access.span()) else {
                unreachable!("method signature");
            };
            self.file
                .members
                .insert(self.file.id(access.field().span()), symbol);
            let mut parameters = parameters.into_iter();
            let Some(expected) = parameters.next() else {
                return Completion::Value(
                    self.error(access.span(), "method signature is missing its receiver"),
                );
            };
            self.solver.equal(
                &expected.ty,
                &receiver,
                self.file
                    .origin(access.target().span(), OriginKind::Argument { index: 0 }),
            );
            let ty = Ty::function_with_parameters(parameters.collect(), *result);
            let completion = if receiver_completes {
                Completion::Value(ty)
            } else {
                Completion::UnreachableValue(ty)
            };
            self.solver
                .record_completion(self.file.id(access.span()), completion.clone());
            return completion;
        }
        if let Expr::PathAccess(path) = expr {
            return self.associated(path, call_span);
        }
        self.expr(expr)
    }

    /// Resolve a type member; instance methods remain unbound with their receiver parameter.
    fn associated(&mut self, path: compose_syntax::ast::PathAccess<'_>, span: Span) -> Completion {
        let owner = self
            .file
            .symbol(path.target().span())
            .and_then(|id| self.file.types.get(&id));
        let members: Vec<_> = self
            .file
            .library_members
            .iter()
            .filter(|member| {
                member.name == path.member().as_str()
                    && match (owner, &member.owner) {
                        (Some(crate::DeclaredType::App(a, _)), crate::DeclaredType::App(b, _)) => {
                            a == b
                        }
                        (Some(a), b) => a == b,
                        (None, _) => false,
                    }
            })
            .map(|member| member.symbol)
            .collect();
        if let [symbol] = members.as_slice() {
            let symbol = *symbol;
            let ty = self.builtin(symbol, span);
            self.file.members.insert(self.file.id(path.span()), symbol);
            self.file
                .members
                .insert(self.file.id(path.member().span()), symbol);
            self.solver
                .record_expression(self.file.id(path.span()), ty.clone());
            Completion::Value(ty)
        } else {
            Completion::Value(self.error(path.span(), "unsupported associated member"))
        }
    }

    /// Check an expression and record its completion under its syntax identity.
    fn expr(&mut self, expr: Expr<'_>) -> Completion {
        let value = self.expr_inner(expr);
        self.solver
            .record_completion(self.file.id(expr.span()), value.clone());
        value
    }

    /// Check a branch's syntactic result type and whether it completes normally.
    fn branch(
        &mut self,
        block: CodeBlock<'_>,
        origin: crate::Origin,
        reachable: bool,
        joined: &mut Option<Ty>,
    ) -> bool {
        let value = self.block(block.to_untyped());

        if let Some(actual) = value.type_for_check() {
            let expected = joined.get_or_insert_with(|| self.solver.fresh(origin.clone()));
            self.solver.equal(expected, actual, origin);
        }
        reachable && value.completes_normally()
    }

    /// Unify completing branches while retaining exits from each branch.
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
            // Still type-check unreachable syntax; only reachable normal values
            // participate in the containing expression's completion.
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
        } else if let Some(joined) = joined {
            Completion::UnreachableValue(joined)
        } else {
            Completion::NoNormalValue
        }
    }

    /// Require Bool and report whether the condition can complete normally.
    fn condition(&mut self, condition: Condition<'_>) -> bool {
        let value = self.expr(condition.expr());
        if let Some(actual) = value.type_for_check() {
            self.solver.equal(
                &Ty::Bool,
                actual,
                self.file
                    .origin(condition.expr().span(), OriginKind::Condition),
            );
        }
        if value.completes_normally() {
            true
        } else {
            self.file.error(
                condition.expr().span(),
                "condition must complete normally with a Bool value",
            );
            false
        }
    }

    /// Check the callee and arguments in source order before constraining the call.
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
        let callee = self.callee(call.callee(), call.span());
        let mut arguments = Vec::new();
        let mut all_types_available = callee.type_for_check().is_some();
        let mut completes_normally = callee.completes_normally();
        for (index, arg) in call.args().items().enumerate() {
            let value = match arg {
                Arg::Pos(expr) => self.expr(expr),
                Arg::Named(named) => {
                    self.expr(named.expr());
                    Completion::Value(self.error(arg.span(), "named arguments are not supported"))
                }
            };
            completes_normally &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                arguments.push(Argument {
                    ty: ty.clone(),
                    origin: self.file.origin(arg.span(), OriginKind::Argument { index }),
                });
            } else {
                all_types_available = false;
            }
        }
        let Some(callee_ty) = callee.type_for_check() else {
            return Completion::NoNormalValue;
        };
        if !all_types_available {
            return Completion::NoNormalValue;
        }
        let ty = self.solver.call(
            callee_ty,
            &arguments,
            &self
                .file
                .origin(call.span(), OriginKind::Call)
                .with_call_site(call_site),
        );
        if completes_normally {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    /// Unify completing elements under the library's Vec identity.
    fn vector_literal(&mut self, literal: compose_syntax::ast::Array<'_>) -> Completion {
        let origin = self.file.origin(literal.span(), OriginKind::Definition);
        let mut element = None;
        let mut completes = true;

        for (index, expr) in literal.elements().enumerate() {
            let value = self.expr(expr);
            completes &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                let element = element.get_or_insert_with(|| self.solver.fresh(origin.clone()));
                self.solver.equal(
                    element,
                    ty,
                    self.file
                        .origin(expr.span(), OriginKind::Argument { index }),
                );
            }
        }

        let Some(name) = self.file.vector.clone() else {
            return Completion::Value(
                self.error(literal.span(), "library does not provide Vec literals"),
            );
        };
        let ty = Ty::App(
            name,
            vec![element.unwrap_or_else(|| self.solver.fresh(origin))],
        );
        if completes {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    /// Check a boolean condition and body; normal completion produces Unit.
    fn while_loop(&mut self, node: compose_syntax::ast::WhileLoop<'_>) -> Completion {
        let completes = self.condition(node.condition());

        self.loop_depth += 1;
        self.block(node.body().to_untyped());
        self.loop_depth -= 1;

        if completes {
            Completion::Value(Ty::Unit)
        } else {
            Completion::UnreachableValue(Ty::Unit)
        }
    }

    /// Bind one Vec element per iteration; normal completion produces Unit.
    fn for_loop(&mut self, node: compose_syntax::ast::ForLoop<'_>) -> Completion {
        let iterable = self.expr(node.iterable());
        let completes = iterable.completes_normally();
        let element = match iterable.type_for_check().cloned() {
            Some(ty) => match self.solver.head(&ty) {
                Ty::App(name, args)
                    if Some(&name) == self.file.vector.as_ref() && args.len() == 1 =>
                {
                    args[0].clone()
                }
                Ty::Unknown(unknown) => Ty::Unknown(unknown),
                Ty::Var(_) if self.file.vector.is_some() => {
                    let element = self.solver.fresh(
                        self.file
                            .origin(node.iterable().span(), OriginKind::Definition),
                    );
                    let expected = Ty::App(
                        self.file.vector.clone().expect("checked"),
                        vec![element.clone()],
                    );
                    self.solver.equal(
                        &expected,
                        &ty,
                        self.file
                            .origin(node.iterable().span(), OriginKind::Argument { index: 0 }),
                    );
                    element
                }
                _ => self.error(node.iterable().span(), "for currently requires a Vec"),
            },
            None => Ty::Unit,
        };

        if let Pattern::Single(Expr::Ident(name)) = node.binding() {
            self.bind(
                name,
                if completes {
                    Completion::Value(element)
                } else {
                    if iterable.type_for_check().is_some() {
                        Completion::UnreachableValue(element)
                    } else {
                        Completion::NoNormalValue
                    }
                },
                false,
            );
        } else {
            self.file.error(
                node.binding().span(),
                "for currently requires a single binding",
            );
        }

        self.loop_depth += 1;
        self.block(node.body().to_untyped());
        self.loop_depth -= 1;

        if completes {
            Completion::Value(Ty::Unit)
        } else if iterable.type_for_check().is_some() {
            Completion::UnreachableValue(Ty::Unit)
        } else {
            Completion::NoNormalValue
        }
    }

    fn class_literal(&mut self, literal: compose_syntax::ast::ClassLiteral<'_>) -> Completion {
        let Some(symbol) = self.file.symbol(literal.target().span()) else {
            return Completion::Value(self.error(literal.target().span(), "unresolved class"));
        };
        let Some(class) = self.file.classes.get(&symbol).cloned() else {
            return Completion::Value(self.error(
                literal.target().span(),
                "class literal requires a class type",
            ));
        };
        let origin = self.file.origin(literal.span(), OriginKind::Definition);
        let substitutions: BTreeMap<_, _> = class
            .parameters
            .iter()
            .map(|parameter| (*parameter, self.solver.fresh(origin.clone())))
            .collect();
        let result = class.ty.lower(&mut self.solver, &origin, &substitutions);
        let mut supplied = BTreeSet::new();
        let mut completes = true;

        for field in literal.fields() {
            let value = self.expr(field.value());
            completes &= value.completes_normally();
            let name = field.name().as_str();
            if !supplied.insert(name.to_owned()) {
                self.file
                    .error(field.name().span(), format!("duplicate field `{name}`"));
                continue;
            }
            let Some(declared) = class.fields.iter().find(|candidate| candidate.name == name)
            else {
                self.file
                    .error(field.name().span(), format!("unknown field `{name}`"));
                continue;
            };
            let expected = declared.ty.lower(&mut self.solver, &origin, &substitutions);
            let field_id = self.file.id(field.name().span());
            self.file.members.insert(field_id, declared.symbol);
            self.solver.record_expression(field_id, expected.clone());
            if let Some(actual) = value.type_for_check() {
                self.solver.equal(
                    &expected,
                    actual,
                    self.file
                        .origin(field.value().span(), OriginKind::Assignment),
                );
            }
        }

        for field in &class.fields {
            if !supplied.contains(&field.name) {
                self.file.error(
                    literal.span(),
                    format!("missing field `{}` in class literal", field.name),
                );
            }
        }

        if completes {
            Completion::Value(result)
        } else {
            Completion::UnreachableValue(result)
        }
    }

    fn class_field(&mut self, access: compose_syntax::ast::FieldAccess<'_>) -> Completion {
        let receiver = self.expr(access.target());
        let Some(receiver_ty) = receiver.type_for_check().cloned() else {
            return Completion::NoNormalValue;
        };
        let head = self.solver.head(&receiver_ty);
        let Ty::App(identity, arguments) = &head else {
            return Completion::Value(self.error(access.span(), "unknown field"));
        };
        let Some(class) = self
            .file
            .classes
            .values()
            .find(|class| &class.identity == identity)
            .cloned()
        else {
            return Completion::Value(self.error(access.span(), "unknown field"));
        };
        let Some(field) = class
            .fields
            .iter()
            .find(|field| field.name == access.field().as_str())
        else {
            let message = format!("unknown field `{}`", access.field().as_str());
            return Completion::Value(self.error(access.field().span(), &message));
        };
        let substitutions = class
            .parameters
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        let ty = field.ty.lower(
            &mut self.solver,
            &self.file.origin(access.span(), OriginKind::Definition),
            &substitutions,
        );
        let field_id = self.file.id(access.field().span());
        self.file.members.insert(field_id, field.symbol);
        self.solver.record_expression(field_id, ty.clone());
        if receiver.completes_normally() {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    /// Lower supported expression forms into body-local constraints.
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
                if let Some(actual) = value.type_for_check() {
                    self.solver.equal(
                        &expected,
                        actual,
                        self.file
                            .origin(unary.expr().span(), OriginKind::Argument { index: 0 }),
                    );
                }
                return if value.completes_normally() {
                    Completion::Value(expected)
                } else {
                    Completion::UnreachableValue(expected)
                };
            }
            Expr::Binary(binary) => {
                let lhs = self.expr(binary.lhs());
                let rhs = self.expr(binary.rhs());
                let expected = match binary.op() {
                    BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod => Ty::Int,
                    BinOp::And | BinOp::Or => Ty::Bool,
                    _ => return Completion::Value(self.error(span, "unsupported binary operator")),
                };
                if let Some(lhs) = lhs.type_for_check() {
                    self.solver.equal(
                        &expected,
                        lhs,
                        self.file
                            .origin(binary.lhs().span(), OriginKind::Argument { index: 0 }),
                    );
                }
                if let Some(rhs) = rhs.type_for_check() {
                    self.solver.equal(
                        &expected,
                        rhs,
                        self.file
                            .origin(binary.rhs().span(), OriginKind::Argument { index: 1 }),
                    );
                }
                let short_circuit =
                    matches!(binary.op(), BinOp::And | BinOp::Or) && lhs.completes_normally();
                return if (lhs.completes_normally() && rhs.completes_normally()) || short_circuit {
                    Completion::Value(expected)
                } else {
                    Completion::UnreachableValue(expected)
                };
            }
            Expr::Array(literal) => return self.vector_literal(literal),
            Expr::ClassLiteral(literal) => return self.class_literal(literal),
            Expr::FieldAccess(access) => return self.class_field(access),
            Expr::WhileLoop(node) => return self.while_loop(node),
            Expr::ForLoop(node) => return self.for_loop(node),
            Expr::Conditional(cond) => return self.conditional(cond),
            Expr::Int(_) => Ty::Int,
            Expr::Str(_) => Ty::Str,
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
            Expr::PathAccess(path) => return self.associated(path, span),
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
        let lowered = ty.ty.lower(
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
                    ty: ty.ty.clone(),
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
    let completion = body.block(block.to_untyped());
    if let Some(actual) = completion.type_for_check() {
        body.solver.equal(
            &result,
            actual,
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
        Expr::Ident(_) | Expr::FieldAccess(_) => true,
        Expr::Parenthesized(par) => is_place(par.expr()),
        _ => false,
    }
}
