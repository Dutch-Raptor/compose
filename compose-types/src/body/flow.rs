//! Statement checking preserves source order and normal-completion information.
//!
//! Blocks settle newly actionable member accesses after each statement. Return
//! and loop checks use the current callable's context, including dead syntax.

use super::{Body, result_span};
use crate::{CallArgumentSlot, Completion, ConditionalBranchSlot, Origin, OriginKind, Ty};
use compose_library::SourceDiagnostic;
use compose_syntax::ast::{
    AssignOp, AstNode, CodeBlock, Condition, Conditional, Expr, Pattern, Statement, code_statements,
};
use compose_syntax::{Span, SyntaxNode};

/// `FlowContext` supplies return and loop expectations for the current callable.
///
/// Entering a callable starts reachable code with no enclosing loop destinations.
/// The enclosing context is restored by the scoped checking operation.
pub(super) struct FlowContext {
    result: ResultExpectation,
    /// Whether the current syntax lacks a normal predecessor.
    unreachable: bool,
    /// Number of enclosing loops in the current callable.
    loop_depth: usize,
}

/// `ResultExpectation` distinguishes module code, fixed results, and inferred lambda results.
enum ResultExpectation {
    /// Executable module code has no return destination.
    Module,
    Fixed {
        /// Result required by a declaration or contextual callable type.
        ty: Ty,
        /// Written result annotation, when one exists, retained for diagnostics.
        requirement: Option<crate::TypeRequirement>,
    },
    /// Lambda result remains open to reachable return and tail constraints.
    Inferred(Ty),
}

impl FlowContext {
    /// `module` creates reachable top-level code without a return destination.
    pub(super) const fn module() -> Self {
        Self {
            result: ResultExpectation::Module,
            unreachable: false,
            loop_depth: 0,
        }
    }

    /// `callable` creates a return destination with fresh reachability and loop context.
    ///
    /// Inferred results do not accept information from unreachable returns.
    ///
    /// # Panics
    /// Panics if an inferred result is supplied with a written requirement.
    pub(super) fn callable(
        ty: Ty,
        inferred: bool,
        requirement: Option<crate::TypeRequirement>,
    ) -> Self {
        Self {
            result: if inferred {
                assert!(
                    requirement.is_none(),
                    "an inferred result has no declaration requirement"
                );
                ResultExpectation::Inferred(ty)
            } else {
                ResultExpectation::Fixed { ty, requirement }
            },
            unreachable: false,
            loop_depth: 0,
        }
    }

    /// `result` returns the current callable's result, if returns are permitted.
    const fn result(&self) -> Option<&Ty> {
        match &self.result {
            ResultExpectation::Module => None,
            ResultExpectation::Fixed { ty, .. } | ResultExpectation::Inferred(ty) => Some(ty),
        }
    }

    /// `checks_return` reports whether this source position may constrain the result.
    const fn checks_return(&self) -> bool {
        !(self.unreachable && matches!(self.result, ResultExpectation::Inferred(_)))
    }

    /// `requirement` returns the written return type used to explain result constraints.
    const fn requirement(&self) -> Option<&crate::TypeRequirement> {
        match &self.result {
            ResultExpectation::Fixed { requirement, .. } => requirement.as_ref(),
            _ => None,
        }
    }
}

impl Body<'_, '_> {
    /// `with_callable` checks a nested callable and restores the enclosing flow on return.
    ///
    /// The nested check shares this body's solver, locals, and member requests.
    /// Return requirements, reachability, and loop destinations are scoped to it.
    pub(super) fn with_callable<T>(
        &mut self,
        result: Ty,
        inferred: bool,
        check: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let enclosing = std::mem::replace(
            &mut self.context,
            FlowContext::callable(result, inferred, None),
        );
        let value = check(self);
        self.context = enclosing;
        value
    }

    /// `block` checks statements in source order without a contextual tail type.
    pub(super) fn block(&mut self, node: &SyntaxNode) -> Completion {
        self.block_with_expected(node, None)
    }

    /// `block_with_expected` checks statements and supplies context to a reachable tail.
    /// Each statement settles newly actionable member accesses before the next
    /// `statement` is checked. Dead syntax is checked without restoring normal completion.
    /// The enclosing reachability state is restored when the block returns.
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

    /// `statement_with_expected` supplies a tail expectation only to expression statements.
    fn statement_with_expected(
        &mut self,
        statement: Statement<'_>,
        expected: Option<&Ty>,
    ) -> Completion {
        match statement {
            Statement::Expr(expr) => self.expr_expected(expr, expected),
            statement => self.statement(statement),
        }
    }

    /// `return_origin` retains the returned expression and any written result requirement.
    /// Returning a named local also retains its identity for inference explanations.
    pub(super) fn return_origin(&self, expression: Option<Expr<'_>>, fallback: Span) -> Origin {
        let mut origin = self.file.origin(
            expression.map_or(fallback, |expr| expr.span()),
            OriginKind::Return,
        );
        origin.requirement = self.context.requirement().cloned();
        if let Some(Expr::Ident(name)) = expression
            && let Some(symbol) = self.file.symbol(name.span())
        {
            origin = origin.with_subject(symbol, name.as_str());
        }
        origin
    }

    /// `statement` checks binding, assignment, expression, and control-transfer syntax.
    /// Return and loop destinations come from the current callable context;
    /// unsupported statements retain recovery information.
    fn statement(&mut self, statement: Statement<'_>) -> Completion {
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
                let expected = if self.context.checks_return() {
                    self.context.result().cloned()
                } else {
                    None
                };
                let value = ret.value().map_or(Completion::Value(Ty::Unit), |expr| {
                    self.expr_expected(expr, expected.as_ref())
                });
                if !self.context.checks_return() {
                    // Still check the operand, but dead returns do not infer the result.
                } else if let Some(expected) = self.context.result().cloned() {
                    if let Some(actual) = value.type_for_check() {
                        self.solver.compatible(
                            &expected,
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

    /// `branch` checks a branch and constrains its normally completing value.
    /// Only a reachable branch can establish or contribute to the joined type.
    fn branch(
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

    /// `conditional` checks a conditional without a contextual result type.
    pub(super) fn conditional(&mut self, cond: Conditional<'_>) -> Completion {
        self.conditional_expected(cond, None)
    }

    /// `conditional_expected` joins reachable, normally completing branches.
    /// A missing else fixes the result to `Unit`. Context is supplied to branch
    /// bodies only when an explicit else permits a non-`Unit` result.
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

    /// `condition` checks an expression and requires Bool when it completes normally.
    fn condition(&mut self, condition: Condition<'_>) -> bool {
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

    /// `while_loop` checks its condition and loop body and produces `Unit` on fallthrough.
    pub(super) fn while_loop(&mut self, node: compose_syntax::ast::WhileLoop<'_>) -> Completion {
        let completes = self.condition(node.condition());
        self.loop_body(node.body());

        if completes {
            Completion::Value(Ty::Unit)
        } else {
            Completion::UnreachableValue(Ty::Unit)
        }
    }

    /// `for_loop` checks a vector iterable and binds its element type for the body.
    /// An unresolved iterable can acquire vector structure from this requirement;
    /// unsupported binding forms and iterables retain diagnostics.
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

        if let Pattern::Error(_) = node.binding() {
            // A broken binding pattern is already reported and binds nothing.
        } else if let Pattern::Single(Expr::Ident(name)) = node.binding() {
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

    /// `loop_body` checks a block with a loop destination scoped to that block.
    fn loop_body(&mut self, body: CodeBlock<'_>) {
        self.context.loop_depth += 1;
        self.block(body.to_untyped());
        self.context.loop_depth -= 1;
    }
}
