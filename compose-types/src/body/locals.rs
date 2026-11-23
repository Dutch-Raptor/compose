//! Local checking registers bindings and enforces reassignment rules.
//!
//! Initializers are checked before bindings become available. Captures retain
//! their source types while disallowing rebinding of the captured name.

use super::Body;
use crate::check::Checker;
use crate::{Completion, Origin, OriginKind, Ty, TypeRequirement, TypeResolver};
use compose_error_codes::E0004_MUTATE_IMMUTABLE_VARIABLE;
use compose_library::SourceDiagnostic;
use compose_resolve::SymbolId;
use compose_syntax::ast::{AstNode, Expr, Ident, LetBinding, Pattern};
use compose_syntax::{Label, Span};
use std::collections::BTreeMap;

/// `LocalBindings` registers local values and enforces their reassignment rules.
///
/// Registration retains the same body-owned type in local lookup and solver
/// output. Captures share that type but always reject rebinding. Rejected writes
/// preserve the earlier assignment trace.
pub(super) struct LocalBindings {
    entries: BTreeMap<SymbolId, Binding>,
}

/// `Binding` retains the available value and the rules for rebinding its name.
struct Binding {
    value: Completion,
    access: BindingAccess,
}

/// `BindingAccess` distinguishes mutable names, fixed parameters, locals, and captures.
enum BindingAccess {
    Mutable,
    /// Read-only parameter or loop binding without a local declaration trace.
    Fixed,
    /// Immutable source local retaining its initialization and assignment history.
    Local {
        /// Source declaration used to explain a rejected reassignment.
        declaration: Span,
        initialization: Initialization,
    },
    Capture,
}

/// `Initialization` retains the first assignment of a local lacking an initializer.
enum Initialization {
    /// Declaration has no initializer and has not accepted a first write.
    Uninitialized,
    /// Declaration supplied an initializer, so the next write is a reassignment.
    Initialized,
    /// A first write was accepted after a declaration without an initializer.
    Assigned(Span),
}

impl LocalBindings {
    /// `new` creates empty local lookup for an isolated declared body.
    pub(super) const fn new() -> Self {
        Self {
            entries: BTreeMap::new(),
        }
    }

    /// `value` returns a binding's completion and type without allowing replacement.
    pub(super) fn value(&self, symbol: SymbolId) -> Option<&Completion> {
        self.entries.get(&symbol).map(|binding| &binding.value)
    }

    /// `capability` reports whether the named binding permits reassignment.
    fn capability(&self, symbol: SymbolId) -> Option<crate::PlaceCapability> {
        self.entries
            .get(&symbol)
            .map(|binding| match binding.access {
                BindingAccess::Mutable => crate::PlaceCapability::Mutable,
                _ => crate::PlaceCapability::ReadOnly,
            })
    }

    /// `bind_parameter` registers a parameter or loop name and its expression result.
    fn bind_parameter(
        &mut self,
        solver: &mut TypeResolver,
        file: &Checker<'_>,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
    ) {
        let access = if mutable {
            BindingAccess::Mutable
        } else {
            BindingAccess::Fixed
        };
        self.register(solver, file, name, value, access);
    }

    /// `declare_local` registers a local and retains its declaration for write errors.
    ///
    /// An uninitialized immutable local permits one first assignment for recovery;
    /// this does not make uninitialized declarations supported source programs.
    fn declare_local(
        &mut self,
        solver: &mut TypeResolver,
        file: &Checker<'_>,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
        uninitialized: bool,
    ) {
        let access = if mutable {
            BindingAccess::Mutable
        } else {
            BindingAccess::Local {
                declaration: name.span(),
                initialization: if uninitialized {
                    Initialization::Uninitialized
                } else {
                    Initialization::Initialized
                },
            }
        };
        self.register(solver, file, name, value, access);
    }

    /// `register` joins resolved lookup, binding types, and declaration expression results.
    ///
    /// A name without a resolved identity is omitted from all three records.
    fn register(
        &mut self,
        solver: &mut TypeResolver,
        file: &Checker<'_>,
        name: Ident<'_>,
        value: Completion,
        access: BindingAccess,
    ) {
        if let Some(symbol) = file.symbol(name.span()) {
            if let Some(ty) = value.type_for_check() {
                solver.bind_symbol(symbol, ty.clone());
            }
            solver.record_completion(file.id(name.span()), value.clone());
            self.entries.insert(symbol, Binding { value, access });
        }
    }

    /// `capture` registers a read-only snapshot of an existing binding's value.
    ///
    /// The captured type shares the source's inference variables. A missing source
    /// returns false without registering a capture or changing solver output.
    pub(super) fn capture(
        &mut self,
        solver: &mut TypeResolver,
        capture: SymbolId,
        source: SymbolId,
    ) -> bool {
        let Some(value) = self.value(source).cloned() else {
            return false;
        };
        if let Some(ty) = value.type_for_check() {
            solver.bind_symbol(capture, ty.clone());
        }
        self.entries.insert(
            capture,
            Binding {
                value,
                access: BindingAccess::Capture,
            },
        );
        true
    }

    /// `check_reassignment` accepts a permitted write or returns its source diagnostic.
    ///
    /// Only an accepted first assignment advances an immutable local's trace.
    /// Captured symbols reject rebinding even when their source value is unavailable.
    fn check_reassignment(
        &mut self,
        file: &Checker<'_>,
        symbol: SymbolId,
        assignment: Span,
    ) -> Result<(), Box<SourceDiagnostic>> {
        let captured_symbol = file.symbols().get(symbol).is_some_and(|symbol| {
            matches!(
                symbol.symbol_origin,
                compose_resolve::symbol::SymbolOrigin::Capture { .. }
            )
        });
        let Some(binding) = self.entries.get_mut(&symbol) else {
            return Err(Box::new(if captured_symbol {
                captured_assignment_diagnostic(assignment)
            } else {
                SourceDiagnostic::error(assignment, "assignment requires a mutable local binding")
            }));
        };
        if captured_symbol || matches!(binding.access, BindingAccess::Capture) {
            return Err(Box::new(captured_assignment_diagnostic(assignment)));
        }
        match &mut binding.access {
            BindingAccess::Mutable => Ok(()),
            BindingAccess::Local {
                declaration,
                initialization,
            } => {
                if matches!(initialization, Initialization::Uninitialized) {
                    *initialization = Initialization::Assigned(assignment);
                    return Ok(());
                }
                let first = match initialization {
                    Initialization::Assigned(span) => Some(*span),
                    _ => None,
                };
                Err(Box::new(immutable_assignment_diagnostic(
                    assignment,
                    *declaration,
                    first,
                )))
            }
            _ => Err(Box::new(SourceDiagnostic::error(
                assignment,
                "assignment requires a mutable local binding",
            ))),
        }
    }
}

/// `captured_assignment_diagnostic` explains the read-only capture binding rule.
fn captured_assignment_diagnostic(assignment: Span) -> SourceDiagnostic {
    SourceDiagnostic::error(assignment, "captured bindings cannot be reassigned")
        .with_hint("create a mutable local copy inside the lambda; rebinding it remains local to that invocation")
}

/// `BindingAnnotation` retains an initializer expectation and its written source requirement.
struct BindingAnnotation {
    /// Body type used to check the initializer.
    ty: Ty,
    /// Type expression location used to retain declaration evidence.
    source: Span,
    /// Complete written requirement; absent for annotations containing placeholders.
    requirement: Option<TypeRequirement>,
}

impl Body<'_, '_> {
    /// `bind` registers a parameter or loop binding with its permitted access.
    pub(super) fn bind(&mut self, name: Ident<'_>, value: Completion, mutable: bool) {
        self.bindings
            .bind_parameter(&mut self.solver, self.file, name, value, mutable);
    }

    /// `bind_local` registers a local after its initializer and annotation are checked.
    fn bind_local(
        &mut self,
        name: Ident<'_>,
        value: Completion,
        mutable: bool,
        uninitialized: bool,
    ) {
        self.bindings.declare_local(
            &mut self.solver,
            self.file,
            name,
            value,
            mutable,
            uninitialized,
        );
    }

    /// `let_binding` checks initialization and annotation before registering the local.
    /// An explicit annotation retains declaration evidence even after a mismatch.
    /// Unannotated bindings share their initializer's type through a local hole.
    pub(super) fn let_binding(&mut self, binding: LetBinding<'_>) -> Completion {
        let initial_value = binding.initial_value();
        let uninitialized = initial_value.is_none();
        let annotation = self.binding_annotation(binding);
        let value = match initial_value {
            Some(expr) => self.expr_expected(expr, annotation.as_ref().map(|entry| &entry.ty)),
            // A broken binding may have lost its `=`; its syntax error stands for the value.
            None if binding.to_untyped().has_errors() => {
                Completion::Value(self.syntax_error_in(binding.to_untyped()))
            }
            None => Completion::Value(self.error(
                binding.span(),
                "uninitialized locals are not supported by static checking",
            )),
        };
        let Pattern::Single(Expr::Ident(name)) = binding.pattern() else {
            let unavailable = match binding.pattern() {
                Pattern::Error(error) => self.syntax_error(error),
                pattern => self.error(pattern.span(), "only simple local bindings are supported"),
            };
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

    /// `binding_annotation` retains the working type, source, and complete requirement.
    fn binding_annotation(&mut self, binding: LetBinding<'_>) -> Option<BindingAnnotation> {
        let annotation = binding.type_annotation()?;
        let owner = self.file.origin(binding.span(), OriginKind::Annotation);
        let (ty, declared) = self.local_annotation(annotation, &owner).into_parts();
        Some(BindingAnnotation {
            ty,
            source: annotation.span(),
            requirement: declared.map(|ty| TypeRequirement {
                span: annotation.annotation_span(),
                ty,
            }),
        })
    }

    /// `place_capability` classifies access independently of inference.
    /// Local names reflect rebinding permission; field places remain writable
    /// regardless of whether their receiver name permits reassignment.
    pub(super) fn place_capability(&self, expr: Expr<'_>) -> Option<crate::PlaceCapability> {
        match expr {
            Expr::Ident(name) => {
                let symbol = self.file.symbol(name.span())?;
                self.bindings.capability(symbol)
            }
            Expr::FieldAccess(_) => Some(crate::PlaceCapability::Mutable),
            Expr::Parenthesized(par) => self.place_capability(par.expr()),
            _ => None,
        }
    }

    /// `place_symbol` resolves the local name beneath parenthesized syntax.
    fn place_symbol(&self, expr: Expr<'_>) -> Option<SymbolId> {
        match expr {
            Expr::Ident(name) => self.file.symbol(name.span()),
            Expr::Parenthesized(paren) => self.place_symbol(paren.expr()),
            _ => None,
        }
    }

    /// `check_assignment` checks an assignment place and advances accepted local writes.
    ///
    /// Visible fields remain writable independently of their receiver binding.
    pub(super) fn check_assignment(&mut self, lhs: Expr<'_>, assignment_span: Span) {
        if matches!(lhs, Expr::FieldAccess(_)) {
            return;
        }
        if !is_place(lhs) {
            self.file
                .error(lhs.span(), "assignment requires a mutable local binding");
            return;
        }
        if let Some(symbol) = self.place_symbol(lhs) {
            if let Err(diagnostic) =
                self.bindings
                    .check_reassignment(self.file, symbol, assignment_span)
            {
                self.file.add_diagnostic(*diagnostic);
            }
        } else if self.place_capability(lhs) != Some(crate::PlaceCapability::Mutable) {
            self.file
                .error(lhs.span(), "assignment requires a mutable local binding");
        }
    }
}

/// `immutable_assignment_diagnostic` retains the declaration and any accepted first write.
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

/// `is_place` reports whether syntax denotes a local name or a field assignment target.
fn is_place(expr: Expr<'_>) -> bool {
    match expr {
        Expr::Ident(_) | Expr::FieldAccess(_) => true,
        Expr::Parenthesized(par) => is_place(par.expr()),
        _ => false,
    }
}
