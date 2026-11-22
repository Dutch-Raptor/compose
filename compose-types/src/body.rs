//! `Body` checking turns resolved source into expression types and checked operations.
//!
//! `check_module` and `check_function` create isolated declared-body sessions.
//! Nested lambdas share inference and deferred member requests while scoping their
//! return and loop context. Successful constraints retain source-order precedence.
//! Finalization returns partial types and diagnostics even when checking fails.
mod annotations;
mod associated;
mod callables;
mod calls;
mod expressions;
mod flow;
mod locals;
mod members;

use crate::check::Checker;
use crate::{OriginKind, Ty, TypeResolver, TypingResult};
use compose_resolve::ExprId;
use compose_syntax::ast::{AstNode, Expr, FnItem, Statement, body_is_malformed, code_statements};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::TypeParameterId;
use std::collections::{BTreeMap, BTreeSet};

/// `Body` checks a declared function or module and its nested lambdas.
///
/// Declared bodies start with isolated locals and inference. Nested lambdas use
/// that same inference session; their captures and flow context are checked
/// according to their own resolved identities and callable destinations.
struct Body<'a, 'b> {
    /// File-owned declarations and diagnostics; inference remains local.
    file: &'a mut Checker<'b>,
    /// Constraints and recovery state for this body.
    solver: TypeResolver,
    /// Locals keyed by resolved symbol identity.
    bindings: locals::LocalBindings,
    /// Own rigid generic binders, also used to validate local annotations.
    generics: BTreeSet<TypeParameterId>,
    /// Declared method owner used when local syntax names `Self`.
    self_type: Option<crate::DeclaredType>,
    /// Result and control-flow state scoped to the current nested body.
    context: flow::FlowContext,
    /// Deferred member lookups and their inference-variable wake-up state.
    members: members::MemberChecking,
    /// Syntax-derived call facts that do not belong to equality solving.
    normalized_calls: BTreeMap<ExprId, crate::NormalizedCall>,
    /// Addressable expressions and their checked write capability.
    place_capabilities: BTreeMap<ExprId, crate::PlaceCapability>,
}

impl<'a, 'b> Body<'a, 'b> {
    /// `new` creates an isolated body using the file's completed interface declarations.
    fn new(file: &'a mut Checker<'b>) -> Self {
        let solver = file.new_solver();
        Self {
            file,
            solver,
            bindings: locals::LocalBindings::new(),
            generics: BTreeSet::new(),
            self_type: None,
            context: flow::FlowContext::module(),
            members: members::MemberChecking::new(),
            normalized_calls: BTreeMap::new(),
            place_capabilities: BTreeMap::new(),
        }
    }

    /// `finish` settles available member work and freezes types with their checked facts.
    ///
    /// Remaining holes retain diagnostics. Capture types are taken from the same
    /// finalized binding table attached to the result.
    fn finish(mut self) -> TypingResult {
        self.settle_obligations();
        let result = self.solver.finish();
        let captures = self
            .file
            .source
            .resolution
            .lambda_captures()
            .iter()
            .filter(|(lambda, _)| result.expression_types().contains_key(lambda))
            .map(|(lambda, captures)| {
                let captures = captures
                    .iter()
                    .filter_map(|binding| {
                        let symbol = self.file.symbols().get(*binding)?;
                        let compose_resolve::symbol::SymbolOrigin::Capture { source, .. } =
                            symbol.symbol_origin
                        else {
                            return None;
                        };
                        Some(crate::TypedCapture {
                            binding: *binding,
                            source,
                            ty: result.binding_types().get(binding)?.clone(),
                        })
                    })
                    .collect();
                (*lambda, captures)
            })
            .collect();
        result.with_body_facts(self.normalized_calls, self.place_capabilities, captures)
    }

    /// `error` records a file diagnostic and imports its cause into this body.
    fn error(&mut self, span: Span, message: &str) -> Ty {
        let cause = self.file.error(span, message);
        self.solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition))
    }

    /// `settle_obligations` resolves projections and accesses enabled by committed body
    /// inference. A settled access can determine a projection's target, so projections
    /// are retried after member settlement.
    fn settle_obligations(&mut self) {
        self.solver.settle_projections();
        self.members.settle(&mut self.solver, self.file);
        self.solver.settle_projections();
    }
}

/// `check_module` checks a well-formed executable module in its own inference session.
/// Malformed bodies are omitted; other bodies retain partial results after errors.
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
    bodies.insert(id, body.finish());
}

/// `check_function` checks a collected declaration independently of its callers.
/// Missing declarations and malformed bodies are omitted. Parameters, defaults,
/// and returns are checked before the completed body result is registered.
pub(crate) fn check_function(
    file: &mut Checker<'_>,
    item: FnItem<'_>,
    bodies: &mut BTreeMap<ExprId, TypingResult>,
) {
    let Some(name) = item.try_name() else {
        return;
    };
    let Some(symbol) = file.function(name.span()) else {
        return;
    };
    let Some(signature) = file.declarations.signature(symbol).cloned() else {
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
    let result = body.configure_function(symbol, item, &signature, &origin);
    body.check_parameter_defaults(item, &signature, &origin);
    body.bind_function_parameters(item, &signature);
    let completion = body.block_with_expected(block.to_untyped(), Some(&result));
    if completion.completes_normally()
        && let Some(actual) = completion.type_for_check()
    {
        body.solver.compatible(
            &result,
            actual,
            body.return_origin(result_expression(block.to_untyped()), block.span()),
        );
    }
    body.settle_obligations();
    bodies.insert(id, body.finish());
}

/// `result_expression` selects a block's final expression when its value is retained.
fn result_expression(node: &SyntaxNode) -> Option<Expr<'_>> {
    code_statements(node)
        .last()
        .filter(|entry| !entry.discarded)
        .and_then(|entry| match entry.statement {
            Statement::Expr(expr) => Some(expr),
            _ => None,
        })
}
/// `result_span` returns a retained tail's location, falling back to the block's span.
fn result_span(node: &SyntaxNode) -> Span {
    result_expression(node).map_or_else(|| node.span(), |expr| expr.span())
}
