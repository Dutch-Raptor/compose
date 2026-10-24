//! Statement checking preserves source order and normal-completion information.
//!
//! Blocks settle newly actionable member accesses after each statement. Return
//! and loop checks use the current callable's context, including dead syntax.

use super::{
    AssignOp, Body, CallArgumentSlot, CodeBlock, Completion, Condition, Conditional,
    ConditionalBranchSlot, Expr, Origin, OriginKind, Pattern, SourceDiagnostic, Span, Statement,
    SyntaxNode, Ty, code_statements, result_span,
};
use compose_syntax::ast::AstNode;

impl Body<'_, '_> {
    /// Check statements in source order, preserving typeable tails after an exit.
    pub(super) fn block(&mut self, node: &SyntaxNode) -> Completion {
        self.block_with_expected(node, None)
    }

    pub(super) fn block_with_expected(
        &mut self,
        node: &SyntaxNode,
        expected: Option<&Ty>,
    ) -> Completion {
        let mut result = Completion::Value(Ty::Unit);
        let entries: Vec<_> = code_statements(node).into_iter().collect();
        let last = entries.len().saturating_sub(1);
        let inherited_unreachable = self.context.unreachable;
        let mut warned = inherited_unreachable;
        for (index, entry) in entries.into_iter().enumerate() {
            self.context.unreachable = inherited_unreachable || !result.completes_normally();
            if self.context.unreachable && !warned {
                self.file.diagnostics.warn(SourceDiagnostic::warning(
                    entry.statement.span(),
                    "unreachable code",
                ));
                warned = true;
            }
            let expectation = (index == last && !entry.discarded && !self.context.unreachable)
                .then_some(expected)
                .flatten();
            let value = self.statement_with_expected(entry.statement, expectation);
            // Service every obligation that became actionable while checking this
            // statement. This preserves source-order diagnostic precedence while
            // still leaving unresolved receiver heads queued for later facts.
            self.settle_obligations();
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
            }
        }
        self.context.unreachable = inherited_unreachable;
        self.solver
            .record_completion(self.file.id(node.span()), result.clone());
        result
    }

    pub(super) fn statement_with_expected(
        &mut self,
        statement: Statement<'_>,
        expected: Option<&Ty>,
    ) -> Completion {
        match statement {
            Statement::Expr(expr) => self.expr_expected(expr, expected),
            statement => self.statement(statement),
        }
    }

    /// Retain the return expression and declared result as diagnostic context.
    pub(super) fn return_origin(&self, expression: Option<Expr<'_>>, fallback: Span) -> Origin {
        let mut origin = self.file.origin(
            expression.map_or(fallback, |expr| expr.span()),
            OriginKind::Return,
        );
        origin
            .requirement
            .clone_from(&self.context.result_requirement);
        if let Some(Expr::Ident(name)) = expression
            && let Some(symbol) = self.file.symbol(name.span())
        {
            origin = origin.with_subject(symbol, name.as_str());
        }
        origin
    }

    /// Lower a statement while tracking return, break, and continue completion.
    pub(super) fn statement(&mut self, statement: Statement<'_>) -> Completion {
        match statement {
            Statement::Expr(expr) => self.expr(expr),
            Statement::Let(binding) => self.let_binding(binding),
            Statement::Assign(assign) => {
                let lhs = self.expr(assign.lhs());
                let rhs = self.expr_expected(assign.rhs(), lhs.type_for_check());
                self.check_assignment(assign.lhs(), assign.lhs().span());
                if let (Some(expected), Some(actual)) = (lhs.type_for_check(), rhs.type_for_check())
                {
                    if assign.op() == AssignOp::Assign {
                        self.solver.compatible(
                            expected,
                            actual,
                            self.file
                                .origin(assign.rhs().span(), OriginKind::Assignment),
                        );
                    } else {
                        self.solver.compatible(
                            &Ty::Int,
                            expected,
                            self.file
                                .origin(assign.lhs().span(), OriginKind::Assignment),
                        );
                        self.solver.compatible(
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
                let expected = if self.context.unreachable && self.context.inferred_result {
                    None
                } else {
                    self.context.result.clone()
                };
                let value = ret.value().map_or(Completion::Value(Ty::Unit), |expr| {
                    self.expr_expected(expr, expected.as_ref())
                });
                if self.context.unreachable && self.context.inferred_result {
                    // Still check the operand, but dead returns do not infer the result.
                } else if let Some(expected) = &self.context.result {
                    if let Some(actual) = value.type_for_check() {
                        self.solver.compatible(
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
                if self.context.loop_depth == 0 {
                    self.file
                        .error(stop.span(), "break is only valid inside a loop");
                }
                Completion::NoNormalValue
            }
            Statement::Continue(next) => {
                if self.context.loop_depth == 0 {
                    self.file
                        .error(next.span(), "continue is only valid inside a loop");
                }
                Completion::NoNormalValue
            }
            Statement::ModuleImport(_) => Completion::Value(
                self.error(statement.span(), "unsupported statement in static checking"),
            ),
        }
    }

    /// Check a branch's syntactic result type and whether it completes normally.
    pub(super) fn branch(
        &mut self,
        block: CodeBlock<'_>,
        origin: crate::Origin,
        reachable: bool,
        joined: &mut Option<Ty>,
        expected: Option<&Ty>,
    ) -> bool {
        let value = self.block_with_expected(block.to_untyped(), expected);

        if reachable
            && value.completes_normally()
            && let Some(actual) = value.type_for_check()
        {
            let expected = joined.get_or_insert_with(|| self.solver.fresh(origin.clone()));
            self.solver.compatible(expected, actual, origin);
        }
        reachable && value.completes_normally()
    }

    /// Unify completing branches while retaining exits from each branch.
    pub(super) fn conditional(&mut self, cond: Conditional<'_>) -> Completion {
        self.conditional_expected(cond, None)
    }

    pub(super) fn conditional_expected(
        &mut self,
        cond: Conditional<'_>,
        expected: Option<&Ty>,
    ) -> Completion {
        let mut reachable = self.condition(cond.condition());
        let implicit_else = cond.cond_else().is_none();
        let mut joined = if implicit_else {
            Some(Ty::Unit)
        } else {
            expected.cloned()
        };
        let branch_expected = (!implicit_else).then_some(expected).flatten();
        let id = self.file.id(cond.span());
        let branch_origin = |block: CodeBlock<'_>, index: ConditionalBranchSlot| {
            (
                result_span(block.to_untyped()),
                OriginKind::branch_result(id, index, implicit_else),
            )
        };
        let (span, kind) = branch_origin(cond.consequent(), ConditionalBranchSlot::from_index(0));
        let mut completes = self.branch(
            cond.consequent(),
            self.file.origin(span, kind),
            reachable,
            &mut joined,
            branch_expected,
        );
        for (index, alt) in cond.cond_alternates().enumerate() {
            // Still type-check unreachable syntax; only reachable normal values
            // participate in the containing expression's completion.
            let condition_completes = self.condition(alt.condition());
            reachable &= condition_completes;
            let (span, kind) = branch_origin(
                alt.consequent(),
                ConditionalBranchSlot::from_index(index + 1),
            );
            completes |= self.branch(
                alt.consequent(),
                self.file.origin(span, kind),
                reachable,
                &mut joined,
                branch_expected,
            );
        }
        if let Some(alt) = cond.cond_else() {
            let index = cond.cond_alternates().count() + 1;
            let (span, kind) =
                branch_origin(alt.consequent(), ConditionalBranchSlot::from_index(index));
            completes |= self.branch(
                alt.consequent(),
                self.file.origin(span, kind),
                reachable,
                &mut joined,
                branch_expected,
            );
        } else {
            completes |= reachable;
        }
        if completes {
            Completion::Value(joined.expect("a completing branch establishes a type"))
        } else {
            Completion::UnreachableValue(Ty::Never)
        }
    }

    /// Require Bool and report whether the condition can complete normally.
    pub(super) fn condition(&mut self, condition: Condition<'_>) -> bool {
        let value = self.expr(condition.expr());
        if value.completes_normally()
            && let Some(actual) = value.type_for_check()
        {
            self.solver.compatible(
                &Ty::Bool,
                actual,
                self.file
                    .origin(condition.expr().span(), OriginKind::Condition),
            );
        }
        value.completes_normally()
    }

    /// Check a boolean condition and body; normal completion produces Unit.
    pub(super) fn while_loop(&mut self, node: compose_syntax::ast::WhileLoop<'_>) -> Completion {
        let completes = self.condition(node.condition());
        self.loop_body(node.body());

        if completes {
            Completion::Value(Ty::Unit)
        } else {
            Completion::UnreachableValue(Ty::Unit)
        }
    }

    /// Bind one Vec element per iteration; normal completion produces Unit.
    pub(super) fn for_loop(&mut self, node: compose_syntax::ast::ForLoop<'_>) -> Completion {
        let iterable = self.expr(node.iterable());
        let completes = iterable.completes_normally();
        let element = match iterable.type_for_check().cloned() {
            Some(ty) => match self.solver.head(&ty) {
                Ty::App(name, args)
                    if Some(&name) == self.file.declarations.vector() && args.len() == 1 =>
                {
                    args[0].clone()
                }
                Ty::Unknown(unknown) => Ty::Unknown(unknown),
                Ty::Var(_) if self.file.declarations.vector().is_some() => {
                    let element = self.solver.fresh(
                        self.file
                            .origin(node.iterable().span(), OriginKind::Definition),
                    );
                    let expected = Ty::App(
                        self.file.declarations.vector().cloned().expect("checked"),
                        vec![element.clone()],
                    );
                    self.solver.compatible(
                        &expected,
                        &ty,
                        self.file.origin(
                            node.iterable().span(),
                            OriginKind::argument(CallArgumentSlot::from_index(0)),
                        ),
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
                } else if iterable.type_for_check().is_some() {
                    Completion::UnreachableValue(element)
                } else {
                    Completion::NoNormalValue
                },
                false,
            );
        } else {
            self.file.error(
                node.binding().span(),
                "for currently requires a single binding",
            );
        }

        self.loop_body(node.body());

        if completes {
            Completion::Value(Ty::Unit)
        } else if iterable.type_for_check().is_some() {
            Completion::UnreachableValue(Ty::Unit)
        } else {
            Completion::NoNormalValue
        }
    }

    pub(super) fn loop_body(&mut self, body: CodeBlock<'_>) {
        self.context.loop_depth += 1;
        self.block(body.to_untyped());
        self.context.loop_depth -= 1;
    }
}
