//! Source-ordered lowering into the AST-independent equality solver.
use crate::check::Checker;
use crate::declared::{InstantiateDeclaration, LowerDeclared};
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

    fn annotation_contains_infer(annotation: AstType<'_>) -> bool {
        match annotation.form() {
            TypeForm::Infer => true,
            TypeForm::Function { parameters, result } => {
                parameters
                    .function_parameters()
                    .any(|parameter| Self::annotation_contains_infer(parameter.ty()))
                    || result.is_some_and(Self::annotation_contains_infer)
            }
            TypeForm::Named { arguments, .. } => arguments
                .is_some_and(|arguments| arguments.items().any(Self::annotation_contains_infer)),
            TypeForm::Unit | TypeForm::Never | TypeForm::Missing => false,
        }
    }

    fn lower_local_annotation(&mut self, annotation: AstType<'_>, owner: &Origin) -> Ty {
        match annotation.form() {
            TypeForm::Infer => self.solver.fresh(owner.clone()),
            TypeForm::Unit => Ty::Unit,
            TypeForm::Never => Ty::Never,
            TypeForm::Missing => self.error(annotation.span(), "missing type annotation"),
            TypeForm::Function { parameters, result } => {
                let parameters = parameters
                    .function_parameters()
                    .map(|parameter| {
                        let ty = self.lower_local_annotation(parameter.ty(), owner);
                        if parameter.is_optional() {
                            compose_typeinfo::FunctionParameter::optional(
                                parameter.name().expect("named").as_str().into(),
                                ty,
                            )
                        } else if parameter.is_variadic() {
                            compose_typeinfo::FunctionParameter::variadic(None, ty)
                        } else {
                            compose_typeinfo::FunctionParameter::positional(ty)
                        }
                    })
                    .collect::<Vec<_>>();
                if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
                    self.file.error(annotation.span(), message);
                }
                let result = match result {
                    Some(result) => self.lower_local_annotation(result, owner),
                    None => self.error(annotation.span(), "missing function result type"),
                };
                Ty::function_with_parameters(parameters, result)
            }
            TypeForm::Named { name, arguments } => {
                if name.as_str() == "Self" && arguments.is_none() {
                    return match self.self_type.clone() {
                        Some(ty) => ty.lower(&mut self.solver, owner, &BTreeMap::new()),
                        None => self.error(
                            annotation.span(),
                            "Self is only available in an interface or impl",
                        ),
                    };
                }
                let Some(symbol) = self.file.symbol(name.span()) else {
                    return self.error(annotation.span(), "unresolved type");
                };
                let arguments: Vec<_> = arguments
                    .into_iter()
                    .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                    .map(|argument| self.lower_local_annotation(argument, owner))
                    .collect();
                if arguments.is_empty()
                    && let Some(parameter) = self
                        .file
                        .source
                        .resolution
                        .symbol_table()
                        .type_parameter_id(symbol)
                        .filter(|id| self.generics.contains(id))
                {
                    return Ty::Param(parameter);
                }
                let Some(template) = self.file.declarations.types().get(&symbol).cloned() else {
                    return self.error(annotation.span(), "unsupported type or type arguments");
                };
                match template {
                    crate::DeclaredType::App(identity, parameters)
                        if parameters.len() == arguments.len() =>
                    {
                        self.solver
                            .require_well_formed(&identity, &arguments, owner);
                        Ty::App(identity, arguments)
                    }
                    template if arguments.is_empty() => template.lower(
                        &mut self.solver,
                        &self.file.origin(annotation.span(), OriginKind::Annotation),
                        &BTreeMap::new(),
                    ),
                    _ => self.error(annotation.span(), "unsupported type or type arguments"),
                }
            }
        }
    }

    fn local_annotation(
        &mut self,
        annotation: AstType<'_>,
        owner: &Origin,
    ) -> (Ty, Option<crate::DeclaredType>) {
        if Self::annotation_contains_infer(annotation) {
            (self.lower_local_annotation(annotation, owner), None)
        } else {
            let declared =
                self.file
                    .annotation_with_self(annotation, &self.generics, self.self_type.as_ref());
            self.file.warn_existential(&declared, annotation.span());
            let lowered = declared.lower(&mut self.solver, owner, &BTreeMap::new());
            (lowered, Some(declared))
        }
    }

    /// Check statements in source order, preserving typeable tails after an exit.
    fn block(&mut self, node: &SyntaxNode) -> Completion {
        self.block_with_expected(node, None)
    }

    fn block_with_expected(&mut self, node: &SyntaxNode, expected: Option<&Ty>) -> Completion {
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
        let annotation = self.binding_annotation(binding);
        let value = match initial_value {
            Some(expr) => self.expr_expected(expr, annotation.as_ref().map(|entry| &entry.ty)),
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
        let ty = if let Some(annotation) = annotation {
            let span = binding
                .initial_value()
                .map_or_else(|| binding.span(), |expr| expr.span());
            let mut origin = self.file.origin(span, OriginKind::Annotation);
            if let Some(requirement) = annotation.requirement.clone() {
                origin = origin.with_requirement(requirement);
            }
            self.solver.compatible(&annotation.ty, &actual, origin);
            let mut origin = Origin::new(
                self.file.id(annotation.source),
                binding
                    .type_annotation()
                    .expect("annotation exists")
                    .annotation_span(),
                OriginKind::Declaration,
            );
            if let Some(requirement) = annotation.requirement {
                origin = origin.with_requirement(requirement);
            }
            self.solver.declared(annotation.ty, &origin)
        } else {
            // A source local owns an inference slot. Binding it to already known
            // information reuses that fact's establishment, including aliases.
            let span = binding
                .initial_value()
                .map_or_else(|| binding.span(), |expr| expr.span());
            let origin = self.file.origin(span, OriginKind::Definition);
            let local = self.solver.fresh(origin.clone());
            self.solver.compatible(&local, &actual, origin);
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

    fn binding_annotation(&mut self, binding: LetBinding<'_>) -> Option<BindingAnnotation> {
        let annotation = binding.type_annotation()?;
        let owner = self.file.origin(binding.span(), OriginKind::Annotation);
        let (ty, declared) = self.local_annotation(annotation, &owner);
        Some(BindingAnnotation {
            ty,
            source: annotation.span(),
            requirement: declared.map(|ty| TypeRequirement {
                span: annotation.annotation_span(),
                ty,
            }),
        })
    }

    /// Retain the return expression and declared result as diagnostic context.
    fn return_origin(&self, expression: Option<Expr<'_>>, fallback: Span) -> Origin {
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

    /// Classify receiver access independently of type inference.
    fn place_capability(&self, expr: Expr<'_>) -> Option<crate::PlaceCapability> {
        match expr {
            Expr::Ident(name) => {
                let symbol = self.file.symbol(name.span())?;
                self.bindings.get(&symbol).map(|binding| {
                    if binding.mutable {
                        crate::PlaceCapability::Mutable
                    } else {
                        crate::PlaceCapability::ReadOnly
                    }
                })
            }
            Expr::FieldAccess(_) => Some(crate::PlaceCapability::Mutable),
            Expr::Parenthesized(par) => self.place_capability(par.expr()),
            _ => None,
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

        if let Some(symbol) = self.place_symbol(lhs)
            && self
                .file
                .source
                .resolution
                .symbol_table()
                .get(symbol)
                .is_some_and(|symbol| {
                    matches!(
                        symbol.symbol_origin,
                        compose_resolve::symbol::SymbolOrigin::Capture { .. }
                    )
                })
        {
            self.file.add_diagnostic(
                SourceDiagnostic::error(
                    assignment_span,
                    "captured bindings cannot be reassigned",
                )
                .with_hint(
                    "create a mutable local copy inside the lambda; rebinding it remains local to that invocation",
                ),
            );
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
            self.file.add_diagnostic(immutable_assignment_diagnostic(
                assignment_span,
                declaration,
                first_assignment,
            ));
        } else if self.place_capability(lhs) != Some(crate::PlaceCapability::Mutable) {
            self.file
                .error(lhs.span(), "assignment requires a mutable local binding");
        }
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

    fn defer_member(
        &mut self,
        receiver: Ty,
        target: Span,
        member: Span,
        name: String,
        access: Span,
        kind: MemberObligationKind,
    ) -> Ty {
        let output = self
            .solver
            .fresh_dependent(&receiver, self.file.origin(access, OriginKind::Definition));
        self.member_obligations.push(MemberObligation {
            receiver,
            output: output.clone(),
            target,
            member,
            name,
            access,
            kind,
            waiting_on: None,
            complete: false,
        });
        output
    }

    /// Requeues member lookups whose inference dependencies have just settled.
    fn wake_committed_obligations(&mut self) {
        self.member_obligations
            .wake(self.solver.take_committed_bindings());
    }

    fn fail_obligation(&mut self, id: MemberObligationId, span: Span, message: impl Into<String>) {
        let cause = self.file.error(span, message);
        let unknown = self
            .solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition));
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &unknown,
            self.file.origin(span, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    fn method_candidates(&self, name: &str, receiver: &Ty, access: Span) -> Vec<FunctionId> {
        let candidates: Vec<_> = self
            .file
            .declarations
            .members()
            .filter(|member| {
                member.name == name
                    && member.receiver != compose_typeinfo::Receiver::Associated
                    && self.method_owner_applies(&member.owner, receiver, access)
            })
            .map(|member| member.symbol)
            .collect();

        let inherent: Vec<_> = candidates
            .iter()
            .copied()
            .filter(|symbol| !self.method_is_interface_member(*symbol))
            .collect();
        if inherent.is_empty() {
            candidates
        } else {
            inherent
        }
    }

    fn method_owner_applies(
        &self,
        owner: &crate::DeclaredType,
        receiver: &Ty,
        access: Span,
    ) -> bool {
        match (owner, receiver) {
            (crate::DeclaredType::App(identity, _), _)
                if self.file.interface.contains(identity) =>
            {
                let visible = self.solver.declares_interface(receiver, identity)
                    || self.file.interface_visible(identity, access);
                visible && self.solver.supports_interface(receiver, identity)
            }
            (crate::DeclaredType::App(owner, _), Ty::App(receiver, _)) => owner == receiver,
            (crate::DeclaredType::Str, Ty::Str)
            | (crate::DeclaredType::Int, Ty::Int)
            | (crate::DeclaredType::Bool, Ty::Bool) => true,
            _ => false,
        }
    }

    fn method_is_interface_member(&self, symbol: FunctionId) -> bool {
        self.file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
            .is_some_and(|member| {
                matches!(
                    &member.owner,
                    crate::DeclaredType::App(identity, _)
                        if self.file.interface.contains(identity)
                )
            })
    }

    fn interface_evidence_mode(
        &self,
        symbol: FunctionId,
        identity: &compose_typeinfo::TypeName,
    ) -> compose_typeinfo::EvidenceMode {
        self.file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .bounds
            .iter()
            .find_map(|(subject, interface, mode)| {
                let subject_is_self = matches!(
                    subject,
                    crate::DeclaredType::Param(parameter)
                        if self.file.interface.self_parameter(identity) == Some(parameter)
                );
                let bound_is_owner = matches!(
                    interface,
                    crate::DeclaredType::App(name, _) if name == identity
                );
                (subject_is_self && bound_is_owner).then_some(*mode)
            })
            .unwrap_or(compose_typeinfo::EvidenceMode::Dynamic)
    }

    fn method_type_arguments(
        &self,
        symbol: FunctionId,
        receiver: &Ty,
    ) -> BTreeMap<TypeParameterId, Ty> {
        let Some(member) = self
            .file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
        else {
            return BTreeMap::new();
        };
        let crate::DeclaredType::App(identity, parameters) = &member.owner else {
            return BTreeMap::new();
        };
        if !self.file.interface.contains(identity) {
            return BTreeMap::new();
        }

        let mode = self.interface_evidence_mode(symbol, identity);
        let Some(Ty::App(_, arguments)) = self.solver.known_interface(receiver, identity, mode)
        else {
            return BTreeMap::new();
        };
        parameters
            .iter()
            .zip(arguments)
            .filter_map(|(parameter, argument)| match parameter {
                crate::DeclaredType::Param(id) => Some((*id, argument)),
                _ => None,
            })
            .collect()
    }

    fn resolve_member_obligation(&mut self, id: MemberObligationId) {
        let head = self.solver.head(&self.member_obligations[id].receiver);
        match head {
            Ty::Var(variable) => self.wait_for_member_receiver(id, variable),
            Ty::Unknown(unknown) => self.propagate_member_failure(id, unknown),
            head => match self.member_obligations[id].kind {
                MemberObligationKind::Field => self.resolve_field_obligation(id, &head),
                MemberObligationKind::Method => self.resolve_method_obligation(id, &head),
            },
        }
    }

    fn wait_for_member_receiver(&mut self, id: MemberObligationId, variable: TyVarId) {
        self.member_obligations.wait_for(id, variable);
    }

    fn propagate_member_failure(&mut self, id: MemberObligationId, unknown: crate::Unknown) {
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &Ty::Unknown(unknown),
            self.file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    fn resolve_field_obligation(&mut self, id: MemberObligationId, receiver: &Ty) {
        let Ty::App(identity, arguments) = receiver else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, "unknown field");
            return;
        };
        let Some(class) = self
            .file
            .declarations
            .classes()
            .find(|class| &class.identity == identity)
            .cloned()
        else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, "unknown field");
            return;
        };
        let name = self.member_obligations[id].name.clone();
        let Some(field) = class
            .fields
            .iter()
            .find(|field| field.name == name)
            .cloned()
        else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, format!("unknown field `{name}`"));
            return;
        };
        let substitutions = class
            .parameters
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        let ty = field.ty.lower(
            &mut self.solver,
            &self
                .file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
            &substitutions,
        );
        let member_id = self.file.id(self.member_obligations[id].member);
        self.file
            .check_member_access(field.symbol, self.member_obligations[id].member);
        self.file
            .expressions
            .select_member(member_id, field.symbol.symbol());
        self.solver.record_expression(member_id, ty.clone());
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &ty,
            self.file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    fn resolve_method_obligation(&mut self, id: MemberObligationId, receiver_head: &Ty) {
        let name = self.member_obligations[id].name.clone();
        let candidates =
            self.method_candidates(&name, receiver_head, self.member_obligations[id].access);
        let [symbol] = candidates.as_slice() else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, format!("unknown or ambiguous method `{name}`"));
            return;
        };
        let access = self.member_obligations[id].access;
        self.file
            .expressions
            .select_member(self.file.id(access), symbol.symbol());
        self.file
            .check_member_access(*symbol, self.member_obligations[id].member);
        let preset = self.method_type_arguments(*symbol, receiver_head);
        let Ty::Fn(parameters, result) = self
            .file
            .declarations
            .signature(*symbol)
            .expect("declared callable")
            .instantiate_with(
                &mut self.solver,
                &self.file.origin(access, OriginKind::Definition),
                preset,
            )
        else {
            unreachable!("method signature")
        };
        let mut parameters = parameters.into_iter();
        let Some(expected) = parameters.next() else {
            self.fail_obligation(id, access, "method signature is missing its receiver");
            return;
        };
        let receiver = self.member_obligations[id].receiver.clone();
        self.solver.compatible(
            &expected.ty,
            &receiver,
            self.file.origin(
                self.member_obligations[id].target,
                OriginKind::argument(CallArgumentSlot::from_index(0)),
            ),
        );
        let method_parameters: Vec<_> = parameters.collect();
        let method_result = *result;
        let ty = Ty::function_with_parameters(method_parameters.clone(), method_result.clone());
        let member_id = self.file.id(self.member_obligations[id].member);
        self.file
            .expressions
            .select_member(member_id, symbol.symbol());
        self.constrain_method_output(id, access, &method_parameters, &method_result, &ty);
        self.member_obligations[id].complete = true;
    }

    fn constrain_method_output(
        &mut self,
        id: MemberObligationId,
        access: Span,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        result: &Ty,
        ty: &Ty,
    ) {
        let output = self.member_obligations[id].output.clone();
        let Ty::Fn(supplied, supplied_result) = self.solver.head(&output) else {
            self.solver.equal(
                &output,
                ty,
                self.file.origin(access, OriginKind::Definition),
            );
            return;
        };
        if supplied.len() != parameters.len() {
            self.solver.equal(
                &output,
                ty,
                self.file.origin(access, OriginKind::Definition),
            );
            return;
        }
        for (index, (expected, actual)) in parameters.iter().zip(&supplied).enumerate() {
            let origin = self
                .solver
                .owner_origin(&actual.ty)
                .unwrap_or_else(|| {
                    self.file.origin(
                        access,
                        OriginKind::argument(CallArgumentSlot::from_index(index)),
                    )
                })
                .with_call_site(crate::CallSite {
                    callee: self.member_obligations[id].member,
                    kind: crate::CallableKind::Method,
                });
            self.solver.compatible(&expected.ty, &actual.ty, origin);
        }
        self.solver.compatible(
            result,
            &supplied_result,
            self.file.origin(access, OriginKind::Definition),
        );
    }

    fn settle_obligations(&mut self) {
        self.wake_committed_obligations();
        while let Some(id) = self.member_obligations.pop_ready() {
            self.resolve_member_obligation(id);
            self.wake_committed_obligations();
        }
    }

    /// Resolve member access and enforce receiver capability before calling.
    fn callee(&mut self, expr: Expr<'_>, call_span: Span) -> Completion {
        if let Expr::FieldAccess(access) = expr {
            let receiver_completion = self.expr(access.target());
            let Some(receiver) = receiver_completion.type_for_check().cloned() else {
                return Completion::NoNormalValue;
            };
            let receiver_completes = receiver_completion.completes_normally();
            let ty = self.defer_member(
                receiver,
                access.target().span(),
                access.field().span(),
                access.field().as_str().to_owned(),
                access.span(),
                MemberObligationKind::Method,
            );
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
        if self.file.source.resolution.program().is_some()
            && let Some(symbol) = self.file.function(path.span())
            && self.file.declarations.signature(symbol).is_some()
        {
            let ty = self.builtin(symbol, span);
            self.solver
                .record_expression(self.file.id(span), ty.clone());
            return Completion::Value(ty);
        }
        let associated = self.associated_owner(path);
        let qualifier_is_interface = associated.qualifier.as_ref().is_none_or(|ty| {
            matches!(
                ty,
                crate::DeclaredType::App(identity, _)
                    if self.file.interface.contains(identity)
            )
        });
        if !qualifier_is_interface {
            return Completion::Value(self.error(
                path.target().span(),
                "qualified implementation path requires an interface after `as`",
            ));
        }
        let members = self.associated_candidates(path, span, &associated);
        let [symbol] = members.as_slice() else {
            return Completion::Value(self.error(path.span(), "unsupported associated member"));
        };
        let symbol = *symbol;
        self.file.check_member_access(symbol, path.member().span());
        let substitutions = self.associated_substitutions(symbol, span, &associated);
        let ty = self
            .file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .instantiate_with(
                &mut self.solver,
                &self.file.origin(span, OriginKind::Definition),
                substitutions,
            );
        self.record_associated_member(path, span, symbol, &ty);
        Completion::Value(ty)
    }

    fn associated_owner(&mut self, path: compose_syntax::ast::PathAccess<'_>) -> AssociatedOwner {
        let owner_symbol = self.file.symbol(path.target().span());
        if let Expr::QualifiedType(qualified) = path.target() {
            let target = self.file.annotation_with_self(
                qualified.target(),
                &self.generics,
                self.self_type.as_ref(),
            );
            let mut qualifier = qualified.interface().map(|interface| {
                self.file
                    .annotation_with_self(interface, &self.generics, self.self_type.as_ref())
            });
            if qualifier.is_none()
                && matches!(&target,crate::DeclaredType::App(identity,_) if self.file.interface.contains(identity))
            {
                qualifier = Some(target.clone());
            }
            return AssociatedOwner {
                owner: Some(target),
                qualifier,
            };
        }
        let owner = self
            .file
            .symbol(path.target().span())
            .and_then(|id| self.file.declarations.types().get(&id))
            .cloned()
            .or_else(|| {
                owner_symbol
                    .and_then(|symbol| {
                        self.file
                            .source
                            .resolution
                            .symbol_table()
                            .type_parameter_id(symbol)
                            .filter(|id| self.generics.contains(id))
                    })
                    .map(crate::DeclaredType::Param)
            });
        AssociatedOwner {
            owner,
            qualifier: None,
        }
    }

    fn associated_candidates(
        &self,
        path: compose_syntax::ast::PathAccess<'_>,
        span: Span,
        associated: &AssociatedOwner,
    ) -> Vec<FunctionId> {
        let mut members: Vec<_> = self
            .file
            .declarations
            .members()
            .filter(|member| {
                member.name == path.member().as_str()
                    && if let Some(crate::DeclaredType::App(identity, _)) = &associated.qualifier {
                        matches!(&member.owner,crate::DeclaredType::App(name,_) if name == identity)
                    } else {
                        match (&associated.owner, &member.owner) {
                            (Some(ty), crate::DeclaredType::App(interface, _))
                                if self.file.interface.contains(interface) =>
                            {
                                let ty = ty.lower(
                                    &mut TypeResolver::new(),
                                    &self.file.origin(span, OriginKind::Annotation),
                                    &BTreeMap::new(),
                                );
                                (self.solver.declares_interface(&ty, interface)
                                    || self.file.interface_visible(interface, span))
                                    && self.solver.supports_interface(&ty, interface)
                            }
                            (
                                Some(crate::DeclaredType::App(a, _)),
                                crate::DeclaredType::App(b, _),
                            ) => a == b,
                            (Some(a), b) => a == b,
                            (None, _) => false,
                        }
                    }
            })
            .map(|member| member.symbol)
            .collect();
        let inherent: Vec<_> = members
            .iter()
            .copied()
            .filter(|symbol| !self.method_is_interface_member(*symbol))
            .collect();
        if !inherent.is_empty() {
            members = inherent;
        }
        members
    }

    fn associated_substitutions(
        &mut self,
        symbol: FunctionId,
        span: Span,
        associated: &AssociatedOwner,
    ) -> BTreeMap<TypeParameterId, Ty> {
        let mut substitutions = BTreeMap::new();
        if let Some(member) = self
            .file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
            && let crate::DeclaredType::App(identity, _) = &member.owner
        {
            if let Some(crate::DeclaredType::App(_, args)) = &associated.qualifier {
                let template =
                    self.file.declarations.types().values().find(
                        |ty| matches!(ty,crate::DeclaredType::App(name,_) if name == identity),
                    );
                if let Some(crate::DeclaredType::App(_, parameters)) = template {
                    for (parameter, argument) in parameters.iter().zip(args) {
                        if let crate::DeclaredType::Param(id) = parameter {
                            substitutions.insert(
                                *id,
                                argument.lower(
                                    &mut self.solver,
                                    &self.file.origin(span, OriginKind::Annotation),
                                    &BTreeMap::new(),
                                ),
                            );
                        }
                    }
                }
            }
            if let Some(self_parameter) = self.file.interface.self_parameter(identity)
                && let Some(owner) = &associated.owner
            {
                // Qualification by an implementation type fixes Self. Qualification
                // by the interface leaves Self for contextual inference.
                if !matches!(owner, crate::DeclaredType::App(name, _) if name == identity) {
                    let ty = owner.lower(
                        &mut self.solver,
                        &self.file.origin(span, OriginKind::Annotation),
                        &BTreeMap::new(),
                    );
                    substitutions.insert(*self_parameter, ty);
                }
            }
        }
        substitutions
    }

    fn record_associated_member(
        &mut self,
        path: compose_syntax::ast::PathAccess<'_>,
        span: Span,
        symbol: FunctionId,
        ty: &Ty,
    ) {
        self.file
            .expressions
            .select_member(self.file.id(path.span()), symbol.symbol());
        self.file
            .expressions
            .select_member(self.file.id(span), symbol.symbol());
        self.file
            .expressions
            .select_member(self.file.id(path.member().span()), symbol.symbol());
        self.solver
            .record_expression(self.file.id(path.span()), ty.clone());
    }

    fn lambda(&mut self, lambda: Lambda<'_>, expected: Option<&Ty>) -> Completion {
        let owner = self.file.origin(lambda.span(), OriginKind::Definition);
        self.bind_lambda_captures(lambda);
        let parameters = self.lambda_parameters(lambda, &owner);
        self.check_lambda_defaults(lambda, &parameters);
        self.bind_lambda_parameters(lambda, &parameters);

        let result = self.solver.fresh(owner.clone());
        let function = Ty::function_with_parameters(parameters, result.clone());
        if let Some(expected) = expected {
            self.solver.compatible(
                expected,
                &function,
                self.file.origin(lambda.span(), OriginKind::Annotation),
            );
        }
        self.check_lambda_body(lambda, &result, &owner, expected.is_none());
        Completion::Value(function)
    }

    fn bind_lambda_captures(&mut self, lambda: Lambda<'_>) {
        let captures = self
            .file
            .source
            .resolution
            .lambda_captures()
            .get(&self.file.id(lambda.span()))
            .cloned()
            .unwrap_or_default();
        for capture in captures {
            let Some(symbol) = self.file.source.resolution.symbol_table().get(capture) else {
                continue;
            };
            let compose_resolve::symbol::SymbolOrigin::Capture { source, .. } =
                symbol.symbol_origin
            else {
                continue;
            };
            let Some(source_binding) = self.bindings.get(&source).cloned() else {
                self.file.error(
                    lambda.span(),
                    "captured value is unavailable in the enclosing body",
                );
                continue;
            };
            if let Some(ty) = source_binding.value.type_for_check() {
                self.solver.bind_symbol(capture, ty.clone());
            }
            self.bindings.insert(
                capture,
                Binding {
                    value: source_binding.value,
                    mutable: false,
                    immutable_local: None,
                },
            );
        }
    }

    fn lambda_parameters(
        &mut self,
        lambda: Lambda<'_>,
        owner: &Origin,
    ) -> Vec<compose_typeinfo::FunctionParameter<Ty>> {
        let mut parameters = Vec::new();
        for param in lambda.params().children() {
            let parameter_ty = if param.is_ref() {
                self.error(param.span(), "reference parameters are not supported")
            } else if param.name().is_none() {
                self.error(param.span(), "only simple lambda parameters are supported")
            } else if let Some(annotation) = param.type_annotation() {
                let (ty, declared) = self.local_annotation(annotation, owner);
                if let Some(declared) = declared {
                    self.solver.declared(
                        ty,
                        &self
                            .file
                            .origin(annotation.span(), OriginKind::Declaration)
                            .with_requirement(TypeRequirement {
                                span: annotation.annotation_span(),
                                ty: declared,
                            }),
                    )
                } else {
                    ty
                }
            } else {
                self.solver.fresh(owner.clone())
            };
            let name = param.name().map(|name| name.as_str().to_owned());
            parameters.push(match param.kind() {
                ParamKind::Defaulted(_) => compose_typeinfo::FunctionParameter::optional(
                    name.expect("named"),
                    parameter_ty,
                ),
                ParamKind::Pos(_) if param.is_variadic() => {
                    compose_typeinfo::FunctionParameter::variadic(name, parameter_ty)
                }
                ParamKind::Pos(_) => compose_typeinfo::FunctionParameter::new(name, parameter_ty),
            });
        }
        if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
            self.file.error(lambda.params().span(), message);
        }
        parameters
    }

    fn check_lambda_defaults(
        &mut self,
        lambda: Lambda<'_>,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
    ) {
        // Defaults are checked before introducing any parameter bindings.
        for (param, parameter) in lambda.params().children().zip(parameters) {
            if let ParamKind::Defaulted(named) = param.kind() {
                let value = self.expr_expected(named.expr(), Some(&parameter.ty));
                if let Some(actual) = value.type_for_check() {
                    self.solver.compatible(
                        &parameter.ty,
                        actual,
                        self.file
                            .origin(named.expr().span(), OriginKind::Annotation),
                    );
                }
            }
        }
    }

    fn bind_lambda_parameters(
        &mut self,
        lambda: Lambda<'_>,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
    ) {
        for (param, parameter) in lambda.params().children().zip(parameters) {
            if let Some(name) = param.name() {
                let ty = if param.is_variadic() {
                    self.file.declarations.vector().cloned().map_or_else(
                        || self.error(param.span(), "variadic binding requires Vec"),
                        |vector| Ty::App(vector, vec![parameter.ty.clone()]),
                    )
                } else {
                    parameter.ty.clone()
                };
                self.bind(name, Completion::Value(ty), param.is_mut());
            }
        }
    }

    fn check_lambda_body(
        &mut self,
        lambda: Lambda<'_>,
        result: &Ty,
        owner: &Origin,
        inferred_result: bool,
    ) {
        let enclosing = self.enter_nested_body(result.clone(), inferred_result);
        let completion = self.block_with_expected(lambda.to_untyped(), Some(result));
        if completion.completes_normally()
            && let Some(actual) = completion.type_for_check()
        {
            self.solver.compatible(
                result,
                actual,
                self.return_origin(result_expression(lambda.to_untyped()), lambda.span()),
            );
        }
        if !completion.completes_normally() && matches!(self.solver.head(result), Ty::Var(_)) {
            self.solver.equal(result, &Ty::Never, owner.clone());
        }
        self.restore_enclosing_body(enclosing);
    }

    /// Enters a nested callable body and returns its enclosing context.
    const fn enter_nested_body(
        &mut self,
        result: Ty,
        inferred_result: bool,
    ) -> EnclosingBodyContext {
        std::mem::replace(
            &mut self.context,
            EnclosingBodyContext {
                result: Some(result),
                inferred_result,
                unreachable: false,
                result_requirement: None,
                loop_depth: 0,
            },
        )
    }

    /// Restores the control-flow and result context after a nested callable body.
    fn restore_enclosing_body(&mut self, enclosing: EnclosingBodyContext) {
        self.context = enclosing;
    }

    /// Check an expression and record its completion under its syntax identity.
    fn expr(&mut self, expr: Expr<'_>) -> Completion {
        self.expr_expected(expr, None)
    }

    fn expr_expected(&mut self, expr: Expr<'_>, expected: Option<&Ty>) -> Completion {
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

    /// Check a branch's syntactic result type and whether it completes normally.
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

    /// Unify completing branches while retaining exits from each branch.
    fn conditional(&mut self, cond: Conditional<'_>) -> Completion {
        self.conditional_expected(cond, None)
    }

    fn conditional_expected(&mut self, cond: Conditional<'_>, expected: Option<&Ty>) -> Completion {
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
        self.settle_obligations();
        let expected_parameters = callee.type_for_check().and_then(|ty| {
            if let Ty::Fn(parameters, _) = self.solver.head(ty) {
                Some(parameters.into_iter().collect::<Vec<_>>())
            } else {
                None
            }
        });
        let mut arguments = Vec::new();
        let mut all_types_available = callee.type_for_check().is_some();
        let mut completes_normally = callee.completes_normally();
        let argument_names: Vec<_> = call
            .args()
            .items()
            .map(|arg| match arg {
                Arg::Named(named) => Some(named.name().as_str().to_owned()),
                Arg::Pos(_) => None,
            })
            .collect();
        let matched = expected_parameters.as_ref().map(|parameters| {
            compose_typeinfo::semantic::match_arguments(parameters, &argument_names)
        });
        self.record_normalized_call(call, expected_parameters.as_deref(), matched.as_ref());
        let matching_failed = self.report_argument_match_failure(
            call,
            expected_parameters.as_deref(),
            &argument_names,
            matched.as_ref(),
        );
        for (index, supplied) in call.args().items().enumerate() {
            let expression = match supplied {
                Arg::Pos(expr) => expr,
                Arg::Named(named) => named.expr(),
            };
            let expected_type = matched
                .as_ref()
                .and_then(|matched| matched.as_ref().ok())
                .and_then(|indices| indices.get(index))
                .and_then(|parameter_slot| {
                    expected_parameters
                        .as_ref()
                        .and_then(|parameters| parameters.get(parameter_slot.index()))
                })
                .map(|parameter| &parameter.ty);
            let value = self.expr_expected(expression, expected_type);
            completes_normally &= value.completes_normally();
            if let Some(ty) = value.type_for_check() {
                arguments.push(Argument {
                    name: argument_names[index].clone(),
                    ty: ty.clone(),
                    origin: self.file.origin(
                        supplied.span(),
                        OriginKind::argument(CallArgumentSlot::from_index(index)),
                    ),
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
        if matching_failed {
            return if let Ty::Fn(_, result) = self.solver.head(callee_ty) {
                Completion::Value(*result)
            } else {
                Completion::NoNormalValue
            };
        }
        let ty = self.solver.call(
            callee_ty,
            &arguments,
            &self
                .file
                .origin(call.span(), OriginKind::Call)
                .with_call_site(call_site),
        );
        if self.solver.head(&ty) == Ty::Never {
            Completion::UnreachableValue(Ty::Never)
        } else if completes_normally {
            Completion::Value(ty)
        } else {
            Completion::UnreachableValue(ty)
        }
    }

    fn record_normalized_call(
        &mut self,
        call: FuncCall<'_>,
        parameters: Option<&[compose_typeinfo::FunctionParameter<Ty>]>,
        matched: Option<&Result<Vec<compose_typeinfo::FunctionParameterSlot>, String>>,
    ) {
        let (Some(parameters), Some(Ok(parameter_indices))) = (parameters, matched) else {
            return;
        };
        let mut normalized: Vec<_> = parameters
            .iter()
            .map(|parameter| match parameter.mode {
                compose_typeinfo::ParameterMode::Positional => None,
                compose_typeinfo::ParameterMode::Variadic => {
                    Some(crate::NormalizedArgument::Variadic(Vec::new()))
                }
                compose_typeinfo::ParameterMode::OptionalNamed => {
                    Some(crate::NormalizedArgument::Default)
                }
            })
            .collect();
        for (argument, parameter) in call.args().items().zip(parameter_indices) {
            let expression = match argument {
                Arg::Pos(expression) => self.file.id(expression.span()),
                Arg::Named(named) => self.file.id(named.expr().span()),
            };
            if let Some(crate::NormalizedArgument::Variadic(expressions)) =
                &mut normalized[parameter.index()]
            {
                expressions.push(expression);
            } else {
                normalized[parameter.index()] =
                    Some(crate::NormalizedArgument::Explicit(expression));
            }
        }
        if let Some(arguments) = normalized.into_iter().collect::<Option<Vec<_>>>() {
            self.normalized_calls.insert(
                self.file.id(call.span()),
                crate::NormalizedCall {
                    callee: self.file.id(call.callee().span()),
                    instantiation: self
                        .file
                        .id(if matches!(call.callee(), Expr::PathAccess(_)) {
                            call.span()
                        } else {
                            call.callee().span()
                        }),
                    receiver: if let Expr::FieldAccess(access) = call.callee() {
                        Some(self.file.id(access.target().span()))
                    } else {
                        None
                    },
                    arguments,
                },
            );
        }
    }

    fn report_argument_match_failure(
        &mut self,
        call: FuncCall<'_>,
        parameters: Option<&[compose_typeinfo::FunctionParameter<Ty>]>,
        names: &[Option<String>],
        matched: Option<&Result<Vec<compose_typeinfo::FunctionParameterSlot>, String>>,
    ) -> bool {
        let Some(Err(message)) = matched else {
            return false;
        };
        let positional_only = parameters.is_some_and(|parameters| {
            parameters
                .iter()
                .all(|parameter| parameter.mode == compose_typeinfo::ParameterMode::Positional)
        });
        if positional_only && names.iter().all(Option::is_none) {
            return false;
        }
        self.file.error(call.args().span(), message.clone());
        true
    }

    /// Unify completing elements under the library's Vec identity.
    fn vector_literal(&mut self, literal: compose_syntax::ast::Array<'_>) -> Completion {
        self.vector_literal_expected(literal, None)
    }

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

    /// Check a boolean condition and body; normal completion produces Unit.
    fn while_loop(&mut self, node: compose_syntax::ast::WhileLoop<'_>) -> Completion {
        let completes = self.condition(node.condition());
        self.loop_body(node.body());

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

    fn loop_body(&mut self, body: CodeBlock<'_>) {
        self.context.loop_depth += 1;
        self.block(body.to_untyped());
        self.context.loop_depth -= 1;
    }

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
            self.file
                .check_member_access(declared.symbol, field.name().span());
            let field_id = self.file.id(field.name().span());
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
        let ty = self.defer_member(
            receiver_ty,
            access.target().span(),
            access.field().span(),
            access.field().as_str().to_owned(),
            access.span(),
            MemberObligationKind::Field,
        );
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
                    if let Some(binding) = self.bindings.get(&symbol) {
                        return binding.value.clone();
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
            _ => self.error(span, "unsupported expression in static checking"),
        };
        Completion::Value(ty)
    }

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

    fn configure_function(
        &mut self,
        symbol: FunctionId,
        item: FnItem<'_>,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) -> Ty {
        self.generics = signature.type_parameters.iter().copied().collect();
        self.self_type = self.file.declarations.method_owner(symbol).cloned();
        self.assume_function_bounds(symbol, signature, origin);
        let result = signature
            .result
            .lower(&mut self.solver, origin, &BTreeMap::new());
        self.context.result = Some(result.clone());
        self.context.result_requirement = item.return_type().map(|annotation| TypeRequirement {
            span: annotation.annotation_span(),
            ty: signature.result.clone(),
        });
        result
    }

    fn assume_function_bounds(
        &mut self,
        symbol: FunctionId,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) {
        for (target, interface, mode) in &signature.bounds {
            let target = target.lower(&mut self.solver, origin, &BTreeMap::new());
            let interface = interface.lower(&mut self.solver, origin, &BTreeMap::new());
            let own_default = self.file.interface.prototype(symbol).is_some()
                && matches!((&target, &interface), (Ty::Param(id), Ty::App(name, _)) if self.file.interface.self_parameter(name) == Some(id));
            self.solver.assume_bound(
                target,
                interface,
                if own_default {
                    compose_typeinfo::EvidenceMode::Concrete
                } else {
                    *mode
                },
            );
        }
    }

    fn check_parameter_defaults(
        &mut self,
        item: FnItem<'_>,
        signature: &crate::DeclaredSignature,
        origin: &Origin,
    ) {
        // No callable parameter is in scope while checking a default expression.
        for (parameter, declared) in item.params().children().zip(&signature.parameters) {
            if let ParamKind::Defaulted(named) = parameter.kind() {
                let expected = declared
                    .ty
                    .lower(&mut self.solver, origin, &BTreeMap::new());
                let value = self.expr_expected(named.expr(), Some(&expected));
                if let Some(actual) = value.type_for_check() {
                    self.solver.compatible(
                        &expected,
                        actual,
                        self.file
                            .origin(named.expr().span(), OriginKind::Annotation),
                    );
                }
            }
        }
    }

    fn bind_function_parameters(&mut self, item: FnItem<'_>, signature: &crate::DeclaredSignature) {
        for (parameter, declared) in item.params().children().zip(&signature.parameters) {
            let lowered = declared.ty.lower(
                &mut self.solver,
                &self.file.origin(parameter.span(), OriginKind::Annotation),
                &BTreeMap::new(),
            );
            let ty = if let Some(annotation) = parameter.type_annotation() {
                self.solver.declared(
                    lowered,
                    &Origin::new(
                        self.file.id(annotation.span()),
                        annotation.annotation_span(),
                        OriginKind::Declaration,
                    )
                    .with_requirement(TypeRequirement {
                        span: annotation.annotation_span(),
                        ty: declared.ty.clone(),
                    }),
                )
            } else {
                lowered
            };
            let names = match parameter.kind() {
                ParamKind::Pos(pattern) => pattern.bindings(),
                ParamKind::Defaulted(named) => vec![named.name()],
            };
            for name in names {
                let binding_ty = if parameter.is_variadic() {
                    self.file.declarations.vector().cloned().map_or_else(
                        || self.error(parameter.span(), "variadic binding requires Vec"),
                        |vector| Ty::App(vector, vec![ty.clone()]),
                    )
                } else {
                    ty.clone()
                };
                self.bind(name, Completion::Value(binding_ty), parameter.is_mut());
            }
        }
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
