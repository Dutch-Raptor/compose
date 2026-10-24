//! Local checking registers bindings and enforces reassignment rules.
//!
//! Initializers are checked before bindings become available. Captures retain
//! their source types while disallowing rebinding of the captured name.

use super::{
    Binding, BindingAnnotation, Body, Completion, Expr, Ident, ImmutableLocal, LetBinding, Origin,
    OriginKind, Pattern, SourceDiagnostic, Span, SymbolId, Ty, TypeRequirement,
    immutable_assignment_diagnostic, is_place,
};
use compose_syntax::ast::AstNode;

impl Body<'_, '_> {
    /// Record a resolved binding without an assignment trace.
    pub(super) fn bind(&mut self, name: Ident<'_>, value: Completion, mutable: bool) {
        self.bind_with_trace(name, value, mutable, None);
    }

    /// Record a local binding together with its declaration for write diagnostics.
    pub(super) fn bind_local(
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
    pub(super) fn bind_with_trace(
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
    pub(super) fn let_binding(&mut self, binding: LetBinding<'_>) -> Completion {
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

    pub(super) fn binding_annotation(
        &mut self,
        binding: LetBinding<'_>,
    ) -> Option<BindingAnnotation> {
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

    /// Classify receiver access independently of type inference.
    pub(super) fn place_capability(&self, expr: Expr<'_>) -> Option<crate::PlaceCapability> {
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
    pub(super) fn place_symbol(&self, expr: Expr<'_>) -> Option<SymbolId> {
        match expr {
            Expr::Ident(name) => self.file.symbol(name.span()),
            Expr::Parenthesized(paren) => self.place_symbol(paren.expr()),
            _ => None,
        }
    }

    /// Enforce local write capability and retain the first-assignment trace.
    pub(super) fn check_assignment(&mut self, lhs: Expr<'_>, assignment_span: Span) {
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
}
