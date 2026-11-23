//! Expression checking produces types together with normal completion.
//!
//! Expected types guide contextual forms, including lambdas, branches, and
//! vectors. Recorded results retain partial types after recoverable errors.

use super::Body;
use crate::declared::{InstantiateDeclaration, LowerDeclared};
use crate::{CallArgumentSlot, Completion, OriginKind, Ty};
use compose_syntax::SyntaxNode;
use compose_syntax::ast::{AstNode, BinOp, Binary, ErrorNode, Expr, UnOp, Unary};
use std::collections::{BTreeMap, BTreeSet};

impl Body<'_, '_> {
    /// `expr` checks and records an expression without an expected type.
    pub(super) fn expr(&mut self, expr: Expr<'_>) -> Completion {
        self.expr_expected(expr, None)
    }

    /// `expr_expected` checks an expression using contextual information where supported.
    /// It records type and completion, then retains any existential conversion.
    /// Unreachable operands keep available checking types without normal completion.
    pub(super) fn expr_expected(&mut self, expr: Expr<'_>, expected: Option<&Ty>) -> Completion {
        if let Some(capability) = self.place_capability(expr) {
            self.place_capabilities
                .insert(self.file.id(expr.span()), capability);
        }
        let mut value = match expr {
            Expr::Lambda(lambda) => self.lambda(lambda, expected),
            Expr::Parenthesized(parenthesized) => {
                self.expr_expected(parenthesized.expr(), expected)
            }
            Expr::CodeBlock(block) => self.block_with_expected(block.to_untyped(), expected),
            Expr::Conditional(conditional) => self.conditional_expected(conditional, expected),
            Expr::Array(literal) => self.vector_literal_expected(literal, expected),
            expr => self.expr_inner(expr),
        };
        if value
            .type_for_check()
            .is_some_and(|ty| self.solver.head(ty) == Ty::Never)
        {
            value = Completion::UnreachableValue(Ty::Never);
        }
        self.solver
            .record_completion(self.file.id(expr.span()), value.clone());
        if let (Some(expected), Some(actual)) = (expected, value.type_for_check())
            && let Some(ty) = self.solver.existential(
                expected,
                actual,
                self.file.origin(expr.span(), OriginKind::Annotation),
            )
        {
            return if value.completes_normally() {
                Completion::Value(ty)
            } else {
                Completion::UnreachableValue(ty)
            };
        }
        value
    }

    /// `vector_literal` checks vector elements without a contextual element type.
    fn vector_literal(&mut self, literal: compose_syntax::ast::Array<'_>) -> Completion {
        self.vector_literal_expected(literal, None)
    }

    /// `vector_literal_expected` checks elements against one shared element type.
    /// A matching contextual vector supplies that type; otherwise a fresh hole is
    /// introduced. Element errors retain independent usable type information.
    fn vector_literal_expected(
        &mut self,
        literal: compose_syntax::ast::Array<'_>,
        expected: Option<&Ty>,
    ) -> Completion {
        let origin = self.file.origin(literal.span(), OriginKind::Definition);
        let mut element = expected.and_then(|expected| match self.solver.head(expected) {
            Ty::App(name, arguments)
                if Some(&name) == self.file.declarations.vector() && arguments.len() == 1 =>
            {
                Some(arguments[0].clone())
            }
            _ => None,
        });
        let mut completes = true;

        for (index, expr) in literal.elements().enumerate() {
            let value = self.expr_expected(expr, element.as_ref());
            completes &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                let element = element.get_or_insert_with(|| self.solver.fresh(origin.clone()));
                self.solver.compatible(
                    element,
                    ty,
                    self.file.origin(
                        expr.span(),
                        OriginKind::argument(CallArgumentSlot::from_index(index)),
                    ),
                );
            }
        }

        if !completes && element.is_none() {
            return Completion::NoNormalValue;
        }

        let Some(name) = self.file.declarations.vector().cloned() else {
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

    /// `class_literal` instantiates a nominal class and checks supplied fields.
    /// Duplicate, absent, and unknown fields retain source diagnostics; supported
    /// fields continue checking against the same generic substitutions.
    fn class_literal(&mut self, literal: compose_syntax::ast::ClassLiteral<'_>) -> Completion {
        let Some(symbol) = self.file.symbol(literal.target().span()) else {
            return Completion::Value(self.error(literal.target().span(), "unresolved class"));
        };
        let Some(class) = self.file.declarations.class(symbol).cloned() else {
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
            // A field without a name has a syntax error and supplies nothing.
            let Some(ident) = field.try_name() else {
                continue;
            };
            let name = ident.as_str();
            if !supplied.insert(name.to_owned()) {
                self.file
                    .error(ident.span(), format!("duplicate field `{name}`"));
                continue;
            }
            let Some(declared) = class.fields.iter().find(|candidate| candidate.name == name)
            else {
                self.file
                    .error(ident.span(), format!("unknown field `{name}`"));
                continue;
            };
            let expected = declared.ty.lower(&mut self.solver, &origin, &substitutions);
            self.file.check_member_access(declared.symbol, ident.span());
            let field_id = self.file.id(ident.span());
            self.file
                .expressions
                .select_member(field_id, declared.symbol.symbol());
            self.solver.record_expression(field_id, expected.clone());
            if let Some(actual) = value.type_for_check() {
                self.solver.compatible(
                    &expected,
                    actual,
                    self.file
                        .origin(field.value().span(), OriginKind::Assignment),
                );
            }
        }

        // In a broken literal a missing field may be one the parser could not read.
        let broken = literal.to_untyped().has_errors();
        for field in &class.fields {
            if !broken && !supplied.contains(&field.name) {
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

    /// `class_field` requests a field type while preserving receiver completion.
    fn class_field(&mut self, access: compose_syntax::ast::FieldAccess<'_>) -> Completion {
        let receiver = self.expr(access.target());
        if access.try_field().is_none() {
            return Completion::Value(self.syntax_error_in(access.to_untyped()));
        }
        let Some(receiver_ty) = receiver.type_for_check().cloned() else {
            return Completion::NoNormalValue;
        };
        let ty = self.members.field(
            &mut self.solver,
            receiver_ty,
            access,
            self.file.origin(access.span(), OriginKind::Definition),
        );
        if receiver.completes_normally() {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    /// `expr_inner` lowers expression forms without contextual syntax handling.
    /// Unsupported forms and unresolved values retain diagnostic-backed recovery types.
    fn expr_inner(&mut self, expr: Expr<'_>) -> Completion {
        let span = expr.span();
        let origin = self.file.origin(span, OriginKind::Definition);
        let ty = match expr {
            Expr::Unary(unary) => return self.unary_expression(unary),
            Expr::Binary(binary) => return self.binary_expression(binary),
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
                if let Some(cause) = self.file.diagnostics.root(self.file.id(span)) {
                    self.solver.import_error(*cause, origin)
                } else if let Some(symbol) = self.file.symbol(name.span()) {
                    if let Some(binding) = self.bindings.value(symbol) {
                        return binding.clone();
                    } else if let Some(signature) = self
                        .file
                        .function(name.span())
                        .and_then(|function| self.file.declarations.signature(function))
                    {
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
            Expr::Error(error) => self.syntax_error(error),
            _ => self.error(span, "unsupported expression in static checking"),
        };
        Completion::Value(ty)
    }

    /// `syntax_error` gives a missing or unparsable piece an unknown type caused by its
    /// syntax error, so nothing that uses it is reported again.
    pub(super) fn syntax_error(&mut self, error: ErrorNode<'_>) -> Ty {
        self.syntax_error_in(error.to_untyped())
    }

    /// `syntax_error_in` gives `node`, which lacks a piece the parser reported missing,
    /// an unknown type caused by that report.
    pub(super) fn syntax_error_in(&mut self, node: &SyntaxNode) -> Ty {
        let cause = self.file.syntax_cause(node, "expected an expression");
        self.solver
            .import_error(cause, self.file.origin(node.span(), OriginKind::Definition))
    }

    /// `unary_expression` checks the operand against the operator's required type.
    fn unary_expression(&mut self, unary: Unary<'_>) -> Completion {
        let value = self.expr(unary.expr());
        let expected = match unary.op() {
            UnOp::Plus | UnOp::Minus => Ty::Int,
            UnOp::Bang => Ty::Bool,
            _ => {
                return Completion::Value(self.error(unary.span(), "unsupported unary operator"));
            }
        };
        if let Some(actual) = value.type_for_check() {
            self.solver.compatible(
                &expected,
                actual,
                self.file.origin(
                    unary.expr().span(),
                    OriginKind::argument(CallArgumentSlot::from_index(0)),
                ),
            );
        }
        if value.completes_normally() {
            Completion::Value(expected)
        } else {
            Completion::UnreachableValue(expected)
        }
    }

    /// `binary_expression` checks supported operators and their normal completion.
    /// Equality requests directional interface evidence. Arithmetic and boolean
    /// operators constrain operands to their respective fixed types.
    fn binary_expression(&mut self, binary: Binary<'_>) -> Completion {
        let lhs = self.expr(binary.lhs());
        let rhs = self.expr(binary.rhs());
        if matches!(binary.op(), BinOp::Eq | BinOp::Neq) {
            let identity = compose_typeinfo::semantic::partial_eq_identity();
            if let (Some(left), Some(right)) = (lhs.type_for_check(), rhs.type_for_check()) {
                self.solver.require_bound(
                    left.clone(),
                    Ty::App(identity.clone(), vec![right.clone()]),
                    compose_typeinfo::EvidenceMode::Dynamic,
                    self.file.origin(binary.span(), OriginKind::Definition),
                );
                self.file
                    .expressions
                    .select_operator(self.file.id(binary.span()), identity);
            }
            return if lhs.completes_normally() && rhs.completes_normally() {
                Completion::Value(Ty::Bool)
            } else {
                Completion::UnreachableValue(Ty::Bool)
            };
        }
        let expected = match binary.op() {
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod => Ty::Int,
            BinOp::And | BinOp::Or => Ty::Bool,
            _ => {
                return Completion::Value(self.error(binary.span(), "unsupported binary operator"));
            }
        };
        if let Some(lhs) = lhs.type_for_check() {
            self.solver.compatible(
                &expected,
                lhs,
                self.file.origin(
                    binary.lhs().span(),
                    OriginKind::argument(CallArgumentSlot::from_index(0)),
                ),
            );
        }
        if let Some(rhs) = rhs.type_for_check() {
            self.solver.compatible(
                &expected,
                rhs,
                self.file.origin(
                    binary.rhs().span(),
                    OriginKind::argument(CallArgumentSlot::from_index(1)),
                ),
            );
        }
        let short_circuit =
            matches!(binary.op(), BinOp::And | BinOp::Or) && lhs.completes_normally();
        if (lhs.completes_normally() && rhs.completes_normally()) || short_circuit {
            Completion::Value(expected)
        } else {
            Completion::UnreachableValue(expected)
        }
    }
}
