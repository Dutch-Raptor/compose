//! Source-ordered lowering into the AST-independent equality solver.
mod annotations;
mod callables;
mod calls;
mod expressions;
mod flow;
mod locals;
mod members;

use crate::check::Checker;
use crate::declared::InstantiateDeclaration;
use crate::{
    Argument, CallArgumentSlot, Completion, ConditionalBranchSlot, Origin, OriginKind, Ty, TyVarId,
    TypeRequirement, TypeResolver, TypingResult,
};
use compose_error_codes::E0004_MUTATE_IMMUTABLE_VARIABLE;
use compose_library::SourceDiagnostic;
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::ast::ty::{Type as AstType, TypeForm};
use compose_syntax::ast::{
    Arg, AssignOp, AstNode, BinOp, Binary, CodeBlock, Condition, Conditional, Expr, FnItem,
    FuncCall, Ident, Lambda, LetBinding, ParamKind, Pattern, Statement, UnOp, Unary,
    body_is_malformed, code_statements,
};
use compose_syntax::{Label, Span, SyntaxNode};
use compose_typeinfo::{FunctionId, TypeParameterId};
use compose_utils::id::ScopedIdStore;
use std::collections::{BTreeMap, BTreeSet, VecDeque};

/// A binding retains completion, access mode, and any local assignment trace.
#[derive(Clone)]
struct Binding {
    /// Initializer completion and type, including non-completing initializers.
    value: Completion,
    /// Whether assignments to this local binding are permitted.
    mutable: bool,
    /// Trace used to explain writes to an immutable local.
    immutable_local: Option<ImmutableLocal>,
}

/// Source trace needed to explain a later write to an immutable local.
#[derive(Clone)]
struct ImmutableLocal {
    /// The local binding's declaration site.
    declaration: Span,
    /// The first write after a declaration without an initializer.
    first_assignment: Option<Span>,
    /// Whether this binding still permits its first assignment.
    uninitialized: bool,
}

#[derive(Clone, Copy)]
enum MemberObligationKind {
    Field,
    Method,
}

struct MemberObligation {
    receiver: Ty,
    output: Ty,
    target: Span,
    member: Span,
    name: String,
    access: Span,
    kind: MemberObligationKind,
    waiting_on: Option<TyVarId>,
    complete: bool,
}

struct AssociatedOwner {
    owner: Option<crate::DeclaredType>,
    qualifier: Option<crate::DeclaredType>,
}

/// Control-flow and result expectations that change at nested body boundaries.
struct EnclosingBodyContext {
    /// Expected result type, absent for an executable module body.
    result: Option<Ty>,
    /// Whether the expected result originated as an inference variable.
    inferred_result: bool,
    /// Whether the current source position has no normal predecessor.
    unreachable: bool,
    /// Declaration requirement used to explain result constraints.
    result_requirement: Option<TypeRequirement>,
    /// Number of loops enclosing the current source position.
    loop_depth: usize,
}

struct BindingAnnotation {
    ty: Ty,
    source: Span,
    requirement: Option<TypeRequirement>,
}

compose_utils::define_scoped_id! {
    struct MemberObligationId;
}

/// Owns identity, readiness, and variable-wakeup mechanics for member obligations.
struct MemberObligations {
    entries: ScopedIdStore<MemberObligationId, MemberObligation>,
    ready: VecDeque<MemberObligationId>,
    watchers: BTreeMap<TyVarId, Vec<MemberObligationId>>,
}

impl MemberObligations {
    /// Creates an empty scheduler for one body.
    fn new() -> Self {
        Self {
            entries: ScopedIdStore::new(),
            ready: VecDeque::new(),
            watchers: BTreeMap::new(),
        }
    }

    /// Stores a newly ready obligation and returns its body-local identity.
    fn push(&mut self, obligation: MemberObligation) -> MemberObligationId {
        let id = self.entries.push(obligation);
        self.ready.push_back(id);
        id
    }

    /// Suspends an obligation until the named inference variable is bound.
    fn wait_for(&mut self, id: MemberObligationId, variable: TyVarId) {
        self.entries[id].waiting_on = Some(variable);
        self.watchers.entry(variable).or_default().push(id);
    }

    /// Requeues incomplete obligations awakened by committed variable bindings.
    fn wake(&mut self, variables: impl IntoIterator<Item = TyVarId>) {
        for variable in variables {
            if let Some(waiting) = self.watchers.remove(&variable) {
                for id in waiting {
                    if !self.entries[id].complete && self.entries[id].waiting_on == Some(variable) {
                        self.entries[id].waiting_on = None;
                        self.ready.push_back(id);
                    }
                }
            }
        }
    }

    /// Returns the next incomplete obligation whose dependencies are ready.
    fn pop_ready(&mut self) -> Option<MemberObligationId> {
        while let Some(id) = self.ready.pop_front() {
            if !self.entries[id].complete && self.entries[id].waiting_on.is_none() {
                return Some(id);
            }
        }
        None
    }
}

impl std::ops::Index<MemberObligationId> for MemberObligations {
    type Output = MemberObligation;

    fn index(&self, id: MemberObligationId) -> &Self::Output {
        &self.entries[id]
    }
}

impl std::ops::IndexMut<MemberObligationId> for MemberObligations {
    fn index_mut(&mut self, id: MemberObligationId) -> &mut Self::Output {
        &mut self.entries[id]
    }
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
    generics: BTreeSet<TypeParameterId>,
    self_type: Option<crate::DeclaredType>,
    /// Result and control-flow state scoped to the current nested body.
    context: EnclosingBodyContext,
    /// Deferred member lookups and their inference-variable wake-up state.
    member_obligations: MemberObligations,
    /// Syntax-derived call facts that do not belong to equality solving.
    normalized_calls: BTreeMap<ExprId, crate::NormalizedCall>,
    /// Addressable expressions and their checked write capability.
    place_capabilities: BTreeMap<ExprId, crate::PlaceCapability>,
}

impl<'a, 'b> Body<'a, 'b> {
    /// Start an isolated module or function body with no enclosing locals.
    fn new(file: &'a mut Checker<'b>) -> Self {
        let mut solver = TypeResolver::new();
        file.configure_solver(&mut solver);
        Self {
            file,
            solver,
            bindings: BTreeMap::new(),
            generics: BTreeSet::new(),
            self_type: None,
            context: EnclosingBodyContext {
                result: None,
                inferred_result: false,
                unreachable: false,
                result_requirement: None,
                loop_depth: 0,
            },
            member_obligations: MemberObligations::new(),
            normalized_calls: BTreeMap::new(),
            place_capabilities: BTreeMap::new(),
        }
    }

    /// Assemble solver output with syntax-derived semantic facts.
    fn finish(self) -> TypingResult {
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
                        let symbol = self.file.source.resolution.symbol_table().get(*binding)?;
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

    /// Report one frontend failure and retain its cause in a recovery type.
    fn error(&mut self, span: Span, message: &str) -> Ty {
        let cause = self.file.error(span, message);
        self.solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition))
    }

    /// Instantiate a library callable for this particular use.
    fn builtin(&mut self, symbol: FunctionId, span: Span) -> Ty {
        self.file
            .expressions
            .select_member(self.file.id(span), symbol.symbol());
        self.file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .instantiate(
                &mut self.solver,
                &self.file.origin(span, OriginKind::Definition),
            )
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
    body.settle_obligations();
    bodies.insert(id, body.finish());
}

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
