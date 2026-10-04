//! File orchestration, declaration collection and diagnostic ownership.
use crate::storage::{IdStore, SessionId};
use crate::{
    DeclaredSignature, DeclaredType, DiagnosticId, Origin, OriginKind, TypeDiagnostic, TypingResult,
};
use compose_library::diag::FileResult;
use compose_library::{SourceDiagnostic, World};
use compose_resolve::symbol::{FieldSymbol, FunctionSymbol, SymbolKey, SymbolKind};
use compose_resolve::{ExprId, ExprIdTable, NameResolver, ResolutionResult, SymbolId};
use compose_syntax::ast::ty::{Type as AstType, TypeForm};
use compose_syntax::ast::{
    AstNode, ClassDecl, Expr, FnItem, ImplBlock, InterfaceDecl, ParamKind, Pattern,
};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::{FieldId, FunctionId, TypeParameterId};
use std::collections::{BTreeMap, BTreeSet};

/// A structured file error. Solver errors retain constraint provenance until rendering.
#[derive(Debug, Clone)]
pub enum CheckDiagnostic {
    /// Parse, resolution, annotation or unsupported-feature failure.
    Frontend(SourceDiagnostic),
    /// Constraint failure or completeness error from a body solver.
    Typing(TypeDiagnostic),
}

impl CheckDiagnostic {
    /// Convert for presentation without filtering or merging errors.
    #[must_use]
    pub fn to_source_diagnostic(&self) -> SourceDiagnostic {
        match self {
            Self::Frontend(d) => d.clone(),
            Self::Typing(d) => d.to_source_diagnostic(),
        }
    }
}

/// Partial semantic output remains available even when the file has errors.
pub struct FileCheckResult {
    ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
    /// Source overrides used for documentation after selecting an implementation.
    pub implementation_members: BTreeMap<(usize, String), FunctionId>,
    prelude_interfaces: std::collections::HashSet<compose_typeinfo::TypeName>,
    /// Member declarations, including their owning contract and receiver kind.
    pub declared_members: Vec<Member>,
    /// Synthetic `Self` binder belonging to each declared interface.
    pub interface_self: std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId>,
    /// Portable declared type of each source type symbol.
    pub type_templates: BTreeMap<SymbolId, DeclaredType>,
    /// Coherent implementation templates visible to this file.
    pub implementations: Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>>,
    /// Maps each implementation's source span to its index in `implementations`.
    pub implementation_sources: BTreeMap<Span, usize>,
    /// Interface contracts selected for member dispatch, keyed by source use.
    pub interface_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    /// Real syntax identities shared by resolution and all body tables.
    pub expression_ids: ExprIdTable,
    /// Resolved names and scopes used during lowering.
    pub resolution: ResolutionResult,
    /// Signatures are independent of their bodies and of all call sites.
    pub signatures: BTreeMap<FunctionId, DeclaredSignature>,
    /// Resolved member uses, including fields, paths, and method calls.
    pub members: BTreeMap<ExprId, SymbolId>,
    /// Declared source field types keyed by their member identity.
    pub member_types: BTreeMap<FieldId, DeclaredType>,
    /// Module and function bodies keyed by their actual syntax identity.
    pub bodies: BTreeMap<ExprId, TypingResult>,
    /// File-wide lookup for every cause, including imported declaration errors.
    pub diagnostics: BTreeMap<DiagnosticId, CheckDiagnostic>,
    /// Non-fatal parser warnings, kept separate from errors.
    pub warnings: Vec<SourceDiagnostic>,
}

/// A callable's validated resolver metadata and portable declared signature.
#[derive(Debug, Clone, Copy)]
pub struct FunctionInfo<'a> {
    /// Validated resolver metadata for the callable declaration.
    pub symbol: FunctionSymbol<'a>,
    /// Portable signature owned by the file report.
    pub signature: &'a DeclaredSignature,
}

/// A field's validated resolver metadata and portable declared type.
#[derive(Debug, Clone, Copy)]
pub struct FieldInfo<'a> {
    /// Validated resolver metadata for the field declaration.
    pub symbol: FieldSymbol<'a>,
    /// Portable field type owned by the file report.
    pub ty: &'a DeclaredType,
}

impl FileCheckResult {
    /// Join a callable declaration's metadata and signature, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    pub fn function(&self, id: FunctionId) -> Option<FunctionInfo<'_>> {
        let symbols = &self.resolution.symbol_table;
        symbols.get(id)?;
        let canonical = FunctionId::from_symbol(symbols.canonical(id.symbol()));
        Some(FunctionInfo {
            symbol: symbols.get(canonical)?,
            signature: self.signatures.get(&canonical)?,
        })
    }

    /// Join a field declaration's metadata and type, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    pub fn field(&self, id: FieldId) -> Option<FieldInfo<'_>> {
        let symbols = &self.resolution.symbol_table;
        symbols.get(id)?;
        let canonical = FieldId::from_symbol(symbols.canonical(id.symbol()));
        Some(FieldInfo {
            symbol: symbols.get(canonical)?,
            ty: self.member_types.get(&canonical)?,
        })
    }

    /// Discover callable receiver members using the same declaration visibility as checking.
    pub fn receiver_members(
        &self,
        receiver: &crate::Type,
        bounds: &[(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)],
        span: Span,
    ) -> Vec<&Member> {
        use crate::declared::LowerDeclared;
        let Some(expression) = self.expression_ids.get_expr_id(span) else {
            return vec![];
        };
        let origin = Origin::new(expression, span, OriginKind::Annotation);
        let mut solver = crate::TypeResolver::new();
        let interfaces = self
            .interface_self
            .keys()
            .cloned()
            .chain(self.prelude_interfaces.iter().cloned())
            .collect();
        solver.interfaces(interfaces, self.implementations.clone());
        for (subject, interface, mode) in bounds {
            let subject = subject.lower(&mut solver, &origin, &BTreeMap::new());
            let interface = interface.lower(&mut solver, &origin, &BTreeMap::new());
            solver.assume_bound(subject, interface, *mode);
        }
        let receiver =
            receiver.map_leaves(&mut |void| match *void {}, &mut |unknown| unknown.clone());
        let mut members: Vec<_> = self
            .declared_members
            .iter()
            .filter(|member| self.member_applies(member, &receiver, bounds, span, &mut solver))
            .collect();

        // Inherent declarations win for the same spelling, as they do at calls.
        let inherent_names: BTreeSet<_> = members
            .iter()
            .filter(|member| !self.is_interface_owner(&member.owner))
            .map(|member| member.name.clone())
            .collect();
        members.retain(|member| {
            !inherent_names.contains(&member.name) || !self.is_interface_owner(&member.owner)
        });
        members
    }

    fn member_applies(
        &self,
        member: &Member,
        receiver: &crate::Ty,
        bounds: &[(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)],
        span: Span,
        solver: &mut crate::TypeResolver,
    ) -> bool {
        if member.receiver == compose_typeinfo::Receiver::Associated {
            return false;
        }

        match &member.owner {
            DeclaredType::App(identity, _) if self.is_interface_owner(&member.owner) => {
                let visible = solver.declares_interface(receiver, identity)
                    || self.interface_visible(identity, span);
                let supported = solver.supports_interface(receiver, identity);
                let has_full_evidence =
                    self.has_full_interface_evidence(receiver, identity, bounds);

                visible && supported && (!self.is_concrete_member(member) || has_full_evidence)
            }
            DeclaredType::App(identity, _) => {
                matches!(receiver, crate::Ty::App(name, _) if name == identity)
            }
            DeclaredType::Int => receiver == &crate::Ty::Int,
            DeclaredType::Bool => receiver == &crate::Ty::Bool,
            DeclaredType::Str => receiver == &crate::Ty::Str,
            _ => false,
        }
    }

    fn is_interface_owner(&self, owner: &DeclaredType) -> bool {
        let DeclaredType::App(identity, _) = owner else {
            return false;
        };
        self.interface_self.contains_key(identity) || self.prelude_interfaces.contains(identity)
    }

    fn has_full_interface_evidence(
        &self,
        receiver: &crate::Ty,
        identity: &compose_typeinfo::TypeName,
        bounds: &[(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)],
    ) -> bool {
        if matches!(receiver, crate::Ty::App(name, _) if name == identity) {
            return false;
        }
        let crate::Ty::Param(receiver_parameter) = receiver else {
            return true;
        };

        bounds.iter().any(|(subject, interface, mode)| {
            *mode == compose_typeinfo::EvidenceMode::Concrete
                && matches!(subject, DeclaredType::Param(parameter) if parameter == receiver_parameter)
                && matches!(interface, DeclaredType::App(name, _) if name == identity)
        })
    }

    /// Whether a contract member requires concrete evidence for its owning interface.
    pub fn is_concrete_member(&self, member: &Member) -> bool {
        let DeclaredType::App(identity, _) = &member.owner else {
            return false;
        };
        self.signatures[&member.symbol]
            .bounds
            .iter()
            .any(|(_, interface, mode)| {
                *mode == compose_typeinfo::EvidenceMode::Concrete
                    && matches!(interface,DeclaredType::App(name,_) if name == identity)
            })
    }
    /// Whether an interface declaration participates in lexical method lookup.
    pub fn interface_visible(&self, identity: &compose_typeinfo::TypeName, span: Span) -> bool {
        interface_visible(
            &self.resolution,
            &self.expression_ids,
            &self.type_templates,
            &self.prelude_interfaces,
            identity,
            span,
        )
    }
    /// Whether all checked declarations and bodies are valid.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        self.diagnostics.is_empty()
    }

    /// Deterministic presentation order, independent of body scheduling.
    #[must_use]
    pub fn source_diagnostics(&self) -> Vec<SourceDiagnostic> {
        let mut diagnostics: Vec<_> = self
            .diagnostics
            .values()
            .map(|diagnostic| match diagnostic {
                CheckDiagnostic::Frontend(d) => d.clone(),
                CheckDiagnostic::Typing(d) => {
                    let mut diagnostic =
                        d.to_source_diagnostic_with_symbols(&self.resolution.symbol_table);
                    if let crate::DiagnosticPayload::MissingImplementation {
                        actual: actual @ crate::Type::Param(_),
                        interface,
                        concrete: true,
                        failure: compose_typeinfo::EvidenceFailure::Missing,
                    } = &d.payload
                    {
                        let subject = actual.map_leaves(&mut |v| match *v {}, &mut |_| d.id);
                        let required = interface.map_leaves(&mut |v| match *v {}, &mut |_| d.id);
                        if let Some((_, _, span)) = self
                            .ordinary_bound_sites
                            .iter()
                            .find(|(ty, bound, _)| *ty == subject && *bound == required)
                        {
                            let symbols = Some(&self.resolution.symbol_table);
                            diagnostic.message = format!(
                                "this operation requires `{}: concrete {}`",
                                actual.display_with_symbols(symbols),
                                interface.display_with_symbols(symbols)
                            )
                            .into();
                            diagnostic.label_message =
                                Some("requires access to concrete members".into());
                            diagnostic.labels.push(compose_syntax::Label::secondary(
                                *span,
                                "this bound guarantees only its dynamic members",
                            ));
                            diagnostic.hints.clear();
                            diagnostic.notes.push("an ordinary interface bound provides access only to dynamic members. Add `concrete` to also access concrete members.".into());
                            diagnostic.code = Some(&compose_error_codes::E0401_CONCRETE_BOUND_REQUIRED);
                            let mut fix = compose_syntax::FixBuilder::new(
                                format!(
                                    "require `{}: concrete {}`",
                                    actual.display_with_symbols(symbols),
                                    interface.display_with_symbols(symbols)
                                ),
                                *span,
                            );
                            fix.insert_before(span, "concrete ");
                            diagnostic.fixes.push(fix.build());
                        }
                    }
                    diagnostic
                }
            })
            .collect();
        diagnostics.sort_by_key(|d| d.span.range().map(|r| (r.start, r.end)));
        diagnostics
    }
}

fn interface_visible(
    resolution: &ResolutionResult,
    ids: &ExprIdTable,
    types: &BTreeMap<SymbolId, DeclaredType>,
    prelude: &std::collections::HashSet<compose_typeinfo::TypeName>,
    identity: &compose_typeinfo::TypeName,
    span: Span,
) -> bool {
    let access_range = span.range();
    let mut current = resolution
        .scopes
        .iter()
        .filter_map(|scope| {
            let compose_resolve::scope::ScopeSource::Expr { expr, .. } = scope.source() else {
                return None;
            };
            let candidate = ids.get_span(*expr)?;
            let candidate_range = candidate.range()?;
            let access_range = access_range.as_ref()?;
            let contains_access = candidate.id() == span.id()
                && candidate_range.start <= access_range.start
                && candidate_range.end >= access_range.end;
            contains_access.then_some((candidate_range.len(), scope))
        })
        .min_by_key(|(length, _)| *length)
        .map(|(_, scope)| scope)
        .or_else(|| {
            let source_module = resolution.modules.get(1).map(|module| module.id);
            resolution.scopes.iter().find(|scope| {
                matches!(
                    scope.source(),
                    compose_resolve::scope::ScopeSource::ModuleRoot { module }
                        if Some(*module) == source_module
                )
            })
        });

    let mut names = BTreeSet::new();
    while let Some(scope) = current {
        for (name, symbol) in scope.bindings() {
            // The nearest binding for a spelling shadows all outer bindings,
            // including a prelude interface with the same display name.
            if names.insert(name.to_owned())
                && matches!(
                    types.get(&resolution.symbol_table.canonical(symbol)),
                    Some(DeclaredType::App(candidate, _)) if candidate == identity
                )
            {
                return true;
            }
        }
        current = scope
            .parent()
            .and_then(|parent| resolution.scopes.iter().find(|scope| scope.id() == parent));
    }
    prelude.contains(identity) && !names.contains(&identity.to_string())
}

/// Member discovery is an adapter concern; the solver sees callable signatures.
#[derive(Clone)]
pub struct Member {
    /// The declaration template used to match the receiver type.
    pub owner: DeclaredType,
    /// Source-visible member spelling.
    pub name: String,
    /// Resolved identity indexing the member's callable signature.
    pub symbol: FunctionId,
    /// Required access to the receiver, or an associated call.
    pub receiver: compose_typeinfo::Receiver,
}

#[derive(Clone)]
pub(crate) struct SourceField {
    pub name: String,
    pub symbol: FieldId,
    pub ty: DeclaredType,
    #[allow(dead_code)]
    pub public: bool,
}

#[derive(Clone)]
pub(crate) struct SourceClass {
    pub identity: compose_typeinfo::TypeName,
    pub parameters: Vec<TypeParameterId>,
    pub ty: DeclaredType,
    pub fields: Vec<SourceField>,
}

/// Shared immutable resolution and portable declarations, plus file-owned errors.
/// Every body creates its own solver; no inference state is shared through this.
pub(crate) struct Checker<'a> {
    ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
    implementation_members: BTreeMap<(usize, String), FunctionId>,
    pub(crate) interface_requirements: std::collections::HashMap<
        compose_typeinfo::TypeName,
        (
            Vec<TypeParameterId>,
            Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)>,
        ),
    >,
    pub(crate) operator_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    pub(crate) method_owners: BTreeMap<FunctionId, DeclaredType>,
    implementation_sources: BTreeMap<Span, usize>,
    member_public: BTreeMap<SymbolId, bool>,
    pub(crate) interface_prototypes: BTreeMap<FunctionId, SyntaxNode>,
    pub interface_methods: std::collections::HashMap<compose_typeinfo::TypeName, Vec<FunctionId>>,
    pub interfaces: std::collections::HashSet<compose_typeinfo::TypeName>,
    library_interfaces: std::collections::HashSet<compose_typeinfo::TypeName>,
    pub(crate) interface_self:
        std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId>,
    pub implementations: Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>>,
    /// Syntax identities shared by every body in this file.
    pub ids: &'a ExprIdTable,
    /// Resolved names and scopes used during lowering.
    pub resolution: &'a ResolutionResult,
    /// Annotation templates keyed by resolved library exports.
    pub types: BTreeMap<SymbolId, DeclaredType>,
    pub classes: BTreeMap<SymbolId, SourceClass>,
    /// Checked library members available for receiver discovery.
    pub library_members: Vec<Member>,
    /// Library identity used by temporary Vec literal and iteration rules.
    pub vector: Option<compose_typeinfo::TypeName>,
    pub signatures: BTreeMap<FunctionId, DeclaredSignature>,
    pub members: BTreeMap<ExprId, SymbolId>,
    pub member_types: BTreeMap<FieldId, DeclaredType>,
    /// File-owned frontend diagnostics imported by individual body solvers.
    pub errors: IdStore<DiagnosticId, SourceDiagnostic>,
    /// Previously reported name/parse failures, keyed by the syntax that caused them.
    pub roots: BTreeMap<ExprId, DiagnosticId>,
    pub warnings: Vec<SourceDiagnostic>,
}

impl Checker<'_> {
    pub(crate) fn warn_existential(&mut self, ty: &DeclaredType, span: Span) {
        match ty {
            DeclaredType::App(identity, arguments) => {
                if self.interfaces.contains(identity) && !self.has_dynamic_member(identity) {
                    let code = &compose_error_codes::W0002_EMPTY_DYNAMIC_SURFACE;
                    let already_reported = self
                        .warnings
                        .iter()
                        .any(|warning| warning.span == span && warning.code == Some(code));
                    if !already_reported {
                        self.warnings.push(
                            SourceDiagnostic::warning(
                                span,
                                format!(
                                    "`{ty}` has no dynamic members; an existential value guarantees only its dynamic members"
                                ),
                            )
                            .with_code(code),
                        );
                    }
                }
                for argument in arguments {
                    self.warn_existential(argument, span);
                }
            }
            DeclaredType::Fn(parameters, result) => {
                for parameter in parameters {
                    self.warn_existential(&parameter.ty, span);
                }
                self.warn_existential(result, span);
            }
            _ => {}
        }
    }

    fn has_dynamic_member(&self, identity: &compose_typeinfo::TypeName) -> bool {
        self.library_members.iter().any(|member| {
            let owned_by_interface = matches!(
                &member.owner,
                DeclaredType::App(owner, _) if owner == identity
            );
            let requires_concrete_evidence =
                self.signatures[&member.symbol]
                    .bounds
                    .iter()
                    .any(|(_, interface, mode)| {
                        *mode == compose_typeinfo::EvidenceMode::Concrete
                            && matches!(
                                interface,
                                DeclaredType::App(owner, _) if owner == identity
                            )
                    });

            owned_by_interface
                && member.receiver != compose_typeinfo::Receiver::Associated
                && !requires_concrete_evidence
        })
    }

    pub(crate) fn interface_visible(
        &self,
        identity: &compose_typeinfo::TypeName,
        span: Span,
    ) -> bool {
        interface_visible(
            self.resolution,
            self.ids,
            &self.types,
            &self.library_interfaces,
            identity,
            span,
        )
    }
    pub(crate) fn check_member_access<K: SymbolKey>(&mut self, symbol: K, span: Span) {
        if self
            .member_public
            .get(&symbol.symbol())
            .copied()
            .unwrap_or(true)
        {
            return;
        }
        let Some(program) = &self.resolution.program else {
            return;
        };
        let Some(home) = self
            .resolution
            .symbol_table
            .get(symbol)
            .map(|symbol| symbol.as_ref().module_id)
        else {
            return;
        };
        let caller = self
            .resolution
            .scopes
            .iter()
            .filter_map(|scope| {
                let compose_resolve::scope::ScopeSource::Expr { module, expr } = scope.source()
                else {
                    return None;
                };
                let candidate = self.ids.get_span(*expr)?;
                if candidate.id() != span.id() {
                    return None;
                }
                let range = candidate.range()?;
                let access = span.range()?;
                (range.start <= access.start && range.end >= access.end)
                    .then_some((range.len(), *module))
            })
            .min_by_key(|(size, _)| *size)
            .map(|(_, module)| module);
        let allowed = caller
            .zip(
                self.resolution
                    .modules
                    .iter()
                    .position(|module| module.id == home),
            )
            .and_then(|(caller, home)| {
                self.resolution
                    .modules
                    .iter()
                    .position(|module| module.id == caller)
                    .map(|caller| (caller, home))
            })
            .is_some_and(|(caller, home)| {
                caller > 0
                    && home > 0
                    && program.index.is_descendant(
                        compose_project::ModuleId(caller - 1),
                        compose_project::ModuleId(home - 1),
                    )
            });
        if !allowed {
            self.error(
                span,
                "member is private to its defining module and descendants",
            );
        }
    }
    fn bounds(
        &mut self,
        bounds: Vec<compose_syntax::ast::Bound<'_>>,
        generics: &BTreeSet<TypeParameterId>,
    ) -> Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)> {
        self.bounds_with_self(bounds, generics, None)
    }

    fn bounds_with_self(
        &mut self,
        bounds: Vec<compose_syntax::ast::Bound<'_>>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)> {
        let mut result = Vec::new();
        for bound in bounds {
            let subject = self.annotation_with_self(bound.subject(), generics, self_ty);
            for (interface, concrete) in bound.requirements() {
                match self.annotation_with_self(interface, generics, self_ty) {
                    DeclaredType::App(name, args) if self.interfaces.contains(&name) => {
                        let applied = DeclaredType::App(name, args);
                        if !concrete {
                            self.ordinary_bound_sites.push((
                                subject.clone(),
                                applied.clone(),
                                interface.span(),
                            ));
                        }
                        result.push((
                            subject.clone(),
                            applied,
                            if concrete {
                                compose_typeinfo::EvidenceMode::Concrete
                            } else {
                                compose_typeinfo::EvidenceMode::Dynamic
                            },
                        ));
                    }
                    _ => {
                        self.error(interface.span(), "bound must name an interface");
                    }
                }
            }
        }
        result
    }

    fn declare_interface(&mut self, item: InterfaceDecl<'_>) {
        let name = item.name();
        if let Some(symbol) = self.symbol(name.span()) {
            let identity = self.source_identity(symbol, name.as_str());
            self.interfaces.insert(identity.clone());
            let self_parameter = self
                .resolution
                .symbol_table
                .type_parameter_id(symbol)
                .expect("interface Self binder");
            self.interface_self.insert(identity.clone(), self_parameter);
            let parameters = item
                .type_args()
                .into_iter()
                .flat_map(|args| args.items())
                .filter_map(|ty| self.type_parameter(ty.ident().span()))
                .map(DeclaredType::Param)
                .collect();
            self.types
                .insert(symbol, DeclaredType::App(identity, parameters));
        }
    }

    fn define_interface(&mut self, item: InterfaceDecl<'_>) {
        let Some(owner) = self
            .symbol(item.name().span())
            .and_then(|s| self.types.get(&s))
            .cloned()
        else {
            return;
        };
        let DeclaredType::App(identity, arguments) = &owner else {
            return;
        };
        let mut methods = Vec::new();
        let self_parameter = self.interface_self[identity];
        let self_ty = DeclaredType::Param(self_parameter);
        let mut parameters: Vec<_> = arguments
            .iter()
            .filter_map(|ty| match ty {
                DeclaredType::Param(id) => Some(*id),
                _ => None,
            })
            .collect();
        parameters.push(self_parameter);
        let generics = parameters.iter().copied().collect();
        let interface_bounds = self.bounds_with_self(item.bounds(), &generics, Some(&self_ty));
        if interface_bounds
            .iter()
            .any(|(subject, _, _)| *subject == self_ty)
        {
            self.error(item.span(), "bounds on interface Self require superinterface semantics, which are not supported; put the condition on a concrete method instead");
        }
        self.interface_requirements.insert(
            identity.clone(),
            (
                parameters
                    .iter()
                    .copied()
                    .filter(|id| *id != self_parameter)
                    .collect(),
                interface_bounds.clone(),
            ),
        );
        for method in item.methods() {
            self.collect_method(method, &parameters, &self_ty, false);
            if let Some(symbol) = method.try_name().and_then(|n| self.function(n.span())) {
                let signature = self.signatures.get_mut(&symbol).expect("collected method");
                signature.bounds.extend(interface_bounds.clone());
                signature.bounds.push((
                    self_ty.clone(),
                    owner.clone(),
                    if method.is_concrete() {
                        compose_typeinfo::EvidenceMode::Concrete
                    } else {
                        compose_typeinfo::EvidenceMode::Dynamic
                    },
                ));
                methods.push(symbol);
                self.interface_prototypes
                    .insert(symbol, method.to_untyped().clone());
            }
            let associated = !method.params().children().next().is_some_and(|param| {
                param.name().is_some_and(|name| name.as_str() == "self")
                    && param.type_annotation().is_none()
            });
            let symbol = self.function(method.name().span()).expect("method symbol");
            let signature = &self.signatures[&symbol];
            fn mentions(ty: &DeclaredType, binder: TypeParameterId) -> bool {
                match ty {
                    DeclaredType::Param(id) => *id == binder,
                    DeclaredType::App(_, args) => args.iter().any(|t| mentions(t, binder)),
                    DeclaredType::Fn(args, result) => {
                        args.iter().any(|p| mentions(&p.ty, binder)) || mentions(result, binder)
                    }
                    _ => false,
                }
            }
            let restricted = associated
                || method.type_args().items().next().is_some()
                || !method.bounds().is_empty()
                || signature
                    .parameters
                    .iter()
                    .skip(1)
                    .any(|p| mentions(&p.ty, self_parameter))
                || mentions(&signature.result, self_parameter);
            if restricted && !method.is_concrete() {
                fn self_position(node: &SyntaxNode) -> Option<Span> {
                    if node
                        .cast::<compose_syntax::ast::Ident<'_>>()
                        .is_some_and(|ident| ident.as_str() == "Self")
                    {
                        return Some(node.span());
                    }
                    node.children().find_map(self_position)
                }
                let position =
                    self_position(method.to_untyped()).unwrap_or_else(|| method.name().span());
                let cause = self.error(
                    position,
                    "this signature requires type-directed dispatch; declare it as `concrete fn`",
                );
                self.errors[cause]
                    .labels
                    .push(compose_syntax::Label::secondary(
                        method.name().span(),
                        "this member requires static dispatch",
                    ));
                if let Some(keyword) = method
                    .to_untyped()
                    .children()
                    .find(|node| node.kind() == compose_syntax::SyntaxKind::FnKW)
                {
                    let mut fix = compose_syntax::FixBuilder::new(
                        "declare this member as concrete fn",
                        method.span(),
                    );
                    fix.insert_before(keyword, "concrete ");
                    self.errors[cause].fixes.push(fix.build());
                }
            }
            self.member_public.insert(symbol.symbol(), true);
            // Associated members were provisionally recorded by collect_method.
            self.library_members.retain(|m| m.symbol != symbol);
            self.library_members.push(Member {
                owner: owner.clone(),
                name: method.name().as_str().into(),
                symbol,
                receiver: if associated {
                    compose_typeinfo::Receiver::Associated
                } else {
                    compose_typeinfo::Receiver::Shared
                },
            });
        }
        self.interface_methods.insert(identity.clone(), methods);
    }
    /// Look up the identity of an AST node already indexed for this file.
    pub(crate) fn id(&self, span: Span) -> ExprId {
        self.ids
            .get_expr_id(span)
            .expect("real AST node was indexed")
    }

    /// Attach source identity and span to a new typing requirement.
    pub(crate) fn origin(&self, span: Span, kind: OriginKind) -> Origin {
        Origin::new(self.id(span), span, kind)
    }

    /// Find the resolved symbol for this syntax occurrence.
    pub(crate) fn symbol(&self, span: Span) -> Option<SymbolId> {
        self.resolution
            .expr_to_symbol
            .get(&self.id(span))
            .map(|symbol| self.resolution.symbol_table.canonical(*symbol))
    }

    pub(crate) fn type_parameter(&self, span: Span) -> Option<TypeParameterId> {
        self.resolution
            .symbol_table
            .type_parameter_id(self.symbol(span)?)
    }

    pub(crate) fn function(&self, span: Span) -> Option<FunctionId> {
        self.resolution.symbol_table.function_id(self.symbol(span)?)
    }

    fn field(&self, span: Span) -> Option<FieldId> {
        self.resolution.symbol_table.field_id(self.symbol(span)?)
    }

    fn source_identity(&self, symbol: SymbolId, fallback: &str) -> compose_typeinfo::TypeName {
        let name = self
            .resolution
            .program
            .as_ref()
            .and_then(|program| {
                program
                    .symbols
                    .iter()
                    .position(|candidate| *candidate == symbol)
                    .map(|position| {
                        program
                            .index
                            .qualified_name(compose_resolve::program::DeclarationId(position))
                    })
            })
            .unwrap_or_else(|| fallback.into());
        compose_typeinfo::TypeName::new(name)
    }

    /// Allocate a file-owned diagnostic that body solvers can reference.
    pub(crate) fn error(&mut self, span: Span, message: impl Into<String>) -> DiagnosticId {
        self.errors
            .push(SourceDiagnostic::error(span, message.into()))
    }

    /// Reuse parser-owned failures for missing syntax instead of reporting duplicates.
    pub(crate) fn missing<'a, Node: AstNode<'a>>(
        &mut self,
        node: Node,
        message: &str,
    ) -> DeclaredType {
        let node = node.to_untyped();
        // A parser-owned hole keeps its original cause rather than being diagnosed again.
        if let Some(cause) = node
            .errors()
            .first()
            .and_then(|e| self.ids.get_expr_id(e.span))
            .and_then(|id| self.roots.get(&id))
        {
            return DeclaredType::Unknown(*cause);
        }
        DeclaredType::Unknown(self.error(node.span(), message))
    }

    /// Resolve an annotation against library templates and in-scope generic binders.
    pub(crate) fn annotation(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<TypeParameterId>,
    ) -> DeclaredType {
        self.annotation_with_self(annotation, generics, None)
    }

    pub(crate) fn annotation_with_self(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> DeclaredType {
        match annotation.form() {
            TypeForm::Unit => DeclaredType::Unit,
            TypeForm::Never => DeclaredType::Never,
            TypeForm::Infer => DeclaredType::Unknown(self.error(
                annotation.span(),
                "inference placeholders are only allowed in local annotations",
            )),
            TypeForm::Missing => self.missing(annotation, "missing type annotation"),
            TypeForm::Function { parameters, result } => {
                let parameters = parameters
                    .function_parameters()
                    .map(|parameter| {
                        let ty = self.annotation_with_self(parameter.ty(), generics, self_ty);
                        if parameter.is_optional() {
                            compose_typeinfo::FunctionParameter::optional(
                                parameter.name().expect("named parameter").as_str().into(),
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
                    self.error(annotation.span(), message);
                }
                DeclaredType::Fn(
                    parameters,
                    Box::new(match result {
                        Some(ty) => self.annotation_with_self(ty, generics, self_ty),
                        None => self.missing(annotation, "missing function result type"),
                    }),
                )
            }
            TypeForm::Named { name, arguments } => {
                if name.as_str() == "Self" && arguments.is_none() {
                    return self_ty.cloned().unwrap_or_else(|| {
                        DeclaredType::Unknown(
                            self.error(annotation.span(), "Self is only available in an impl"),
                        )
                    });
                }
                if let Some(cause) = self.roots.get(&self.id(name.span())) {
                    return DeclaredType::Unknown(*cause);
                }
                let Some(symbol) = self.symbol(name.span()) else {
                    return self.missing(annotation, "unresolved type");
                };
                let args: Vec<_> = arguments
                    .into_iter()
                    .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                    .map(|ty| self.annotation_with_self(ty, generics, self_ty))
                    .collect();
                if args.is_empty()
                    && let Some(parameter) = self
                        .resolution
                        .symbol_table
                        .type_parameter_id(symbol)
                        .filter(|id| generics.contains(id))
                {
                    return DeclaredType::Param(parameter);
                }
                if let Some(ty) = self.types.get(&symbol) {
                    match ty {
                        DeclaredType::App(name, parameters) if parameters.len() == args.len() => {
                            return DeclaredType::App(name.clone(), args);
                        }
                        DeclaredType::App(..) => {}
                        _ if args.is_empty() => return ty.clone(),
                        _ => {}
                    }
                }
                DeclaredType::Unknown(self.error(
                    annotation.span(),
                    "unsupported type, type arguments, or captured generic parameter",
                ))
            }
        }
    }

    /// Collect a function signature before checking its body or call sites.
    fn collect(&mut self, item: FnItem<'_>) {
        if item.try_body().is_none() {
            self.error(item.span(), "function declaration requires a body");
        }
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.function(name.span()) else {
            return;
        };
        let mut type_parameters = Vec::new();
        for ty in item.type_args().items() {
            match ty.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => {
                    if let Some(id) = self.type_parameter(name.span()) {
                        type_parameters.push(id);
                    }
                }
                _ => {
                    self.error(ty.span(), "generic parameters must be simple names");
                }
            }
        }
        let generics = type_parameters.iter().copied().collect();
        let bounds = self.bounds(item.bounds(), &generics);
        let parameters = item
            .params()
            .children()
            .map(|param| {
                if param.is_ref() || param.name().is_none() {
                    return compose_typeinfo::FunctionParameter::new(
                        None,
                        DeclaredType::Unknown(
                            self.error(param.span(), "only simple value parameters are supported"),
                        ),
                    );
                }
                let name = param.name().map(|name| name.as_str().to_owned());
                let ty = match param.type_annotation() {
                    Some(ty) => self.annotation(ty, &generics),
                    None => self.missing(param, "parameter requires a type annotation"),
                };
                match param.kind() {
                    ParamKind::Named(_) => {
                        compose_typeinfo::FunctionParameter::optional(name.expect("named"), ty)
                    }
                    _ if param.is_variadic() => {
                        compose_typeinfo::FunctionParameter::variadic(name, ty)
                    }
                    _ => compose_typeinfo::FunctionParameter::new(name, ty),
                }
            })
            .collect::<Vec<_>>();
        if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
            self.error(item.params().span(), message);
        }
        let result = match item.return_type() {
            Some(ty) => self.annotation(ty, &generics),
            None => DeclaredType::Unit,
        };
        self.signatures.insert(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
                bounds,
            },
        );
    }

    fn declare_class(&mut self, class: ClassDecl<'_>) {
        let Some(name) = class.try_name() else {
            return;
        };
        let Some(symbol) = self.symbol(name.span()) else {
            return;
        };
        let parameters: Vec<_> = class
            .type_args()
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeArgs::items)
            .filter_map(|parameter| match parameter.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => self.type_parameter(name.span()),
                _ => {
                    self.error(parameter.span(), "generic parameters must be simple names");
                    None
                }
            })
            .collect();
        let identity = self.source_identity(symbol, name.as_str());
        let ty = DeclaredType::App(
            identity.clone(),
            parameters
                .iter()
                .copied()
                .map(DeclaredType::Param)
                .collect(),
        );
        self.types.insert(symbol, ty.clone());
        self.classes.insert(
            symbol,
            SourceClass {
                identity,
                parameters,
                ty,
                fields: Vec::new(),
            },
        );
    }

    fn define_class(&mut self, class: ClassDecl<'_>) {
        let Some(symbol) = class.try_name().and_then(|name| self.symbol(name.span())) else {
            return;
        };
        let Some(parameters) = self
            .classes
            .get(&symbol)
            .map(|class| class.parameters.clone())
        else {
            return;
        };
        let generics = parameters.iter().copied().collect();
        let fields = class
            .fields()
            .filter_map(|field| {
                let symbol = self.field(field.name().span())?;
                let ty = self.annotation(field.ty(), &generics);
                self.member_types.insert(symbol, ty.clone());
                self.member_public
                    .insert(symbol.symbol(), field.is_public());
                Some(SourceField {
                    name: field.name().as_str().to_owned(),
                    symbol,
                    ty,
                    public: field.is_public(),
                })
            })
            .collect();
        self.classes
            .get_mut(&symbol)
            .expect("declared class")
            .fields = fields;
    }

    fn collect_impl(&mut self, implementation: ImplBlock<'_>) {
        let impl_parameters: Vec<_> = implementation
            .type_args()
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeArgs::items)
            .filter_map(|parameter| match parameter.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => self.type_parameter(name.span()),
                _ => {
                    self.error(parameter.span(), "generic parameters must be simple names");
                    None
                }
            })
            .collect();
        let generics: BTreeSet<_> = impl_parameters.iter().copied().collect();
        let bounds = self.bounds(implementation.bounds(), &generics);
        let owner_symbol = self.symbol(implementation.target().ident().span());
        let interface = implementation
            .interface()
            .map(|annotation| self.annotation(annotation, &generics));
        if interface.is_none() && self.resolution.program.is_some() {
            let impl_module =
                self.resolution
                    .scopes
                    .iter()
                    .find_map(|scope| match scope.source() {
                        compose_resolve::scope::ScopeSource::Expr { module, expr }
                            if *expr == self.id(implementation.span()) =>
                        {
                            Some(*module)
                        }
                        _ => None,
                    });
            let home = owner_symbol
                .and_then(|symbol| self.resolution.symbol_table.get(symbol))
                .map(|symbol| symbol.module_id);
            if impl_module
                .zip(home)
                .is_some_and(|(module, home)| module != home)
            {
                self.error(
                    implementation.span(),
                    "inherent implementation must be in the class's defining module",
                );
                return;
            }
        }
        if interface.is_none()
            && owner_symbol.is_none_or(|symbol| !self.classes.contains_key(&symbol))
        {
            self.error(
                implementation.target().span(),
                "inherent impl target must be a class declared in this file",
            );
            return;
        }
        let owner = self.annotation(implementation.target(), &generics);
        let interface = match interface {
            Some(DeclaredType::App(name, args)) if self.interfaces.contains(&name) => {
                Some(DeclaredType::App(name, args))
            }
            Some(_) => {
                self.error(implementation.span(), "impl requires an interface");
                return;
            }
            None => None,
        };
        if let Some(interface) = &interface {
            let DeclaredType::App(identity, _) = interface else {
                unreachable!("validated interface")
            };
            let owned_interface = self.interface_methods.contains_key(identity);
            let locals: std::collections::HashSet<_> = self
                .classes
                .values()
                .map(|c| c.identity.clone())
                .chain(self.interface_methods.keys().cloned())
                .collect();
            let mut slots = vec![&owner];
            if let DeclaredType::App(_, args) = interface {
                slots.extend(args);
            }
            let first_local = slots
                .iter()
                .position(|ty| matches!(ty, DeclaredType::App(name, _) if locals.contains(name)));
            fn uncovered(ty: &DeclaredType) -> bool {
                match ty {
                    DeclaredType::Param(_) => true,
                    DeclaredType::Fn(args, result) => {
                        args.iter().any(|p| uncovered(&p.ty)) || uncovered(result)
                    }
                    _ => false,
                }
            }
            if !owned_interface
                && first_local.is_none_or(|index| slots[..index].iter().any(|ty| uncovered(ty)))
            {
                self.error(
                    implementation.span(),
                    "foreign interface impl requires an outer local nominal type in Self or an interface argument, with no uncovered parameters before it",
                );
                return;
            }
            let candidate = compose_typeinfo::InterfaceImplementation {
                interface: interface.clone(),
                target: owner.clone(),
                bounds: bounds.clone(),
            };
            let mut constrained = BTreeSet::new();
            compose_typeinfo::coherence::parameters(&owner, &mut |id| {
                constrained.insert(id);
            });
            compose_typeinfo::coherence::parameters(interface, &mut |id| {
                constrained.insert(id);
            });
            if impl_parameters.iter().any(|id| !constrained.contains(id)) {
                self.error(implementation.span(), "implementation parameter must be constrained by its target or applied interface; a where clause alone does not constrain it");
                return;
            }
            if self
                .implementations
                .iter()
                .any(|i| compose_typeinfo::coherence::implementations_overlap(i, &candidate))
            {
                self.error(
                    implementation.span(),
                    "overlapping interface implementation",
                );
                return;
            }
            self.implementation_sources
                .insert(implementation.span(), self.implementations.len());
            self.implementations.push(candidate);
        }
        for method in implementation.methods() {
            if method.try_body().is_none() {
                self.error(method.span(), "implementation method requires a body");
            }
            self.collect_method(method, &impl_parameters, &owner, interface.is_none());
            if let Some(symbol) = method.try_name().and_then(|n| self.function(n.span())) {
                if let Some(signature) = self.signatures.get_mut(&symbol) {
                    signature.bounds.extend(bounds.clone());
                }
                if let Some(index) = self.implementation_sources.get(&implementation.span()) {
                    self.implementation_members
                        .insert((*index, method.name().as_str().into()), symbol);
                }
            }
        }
        if let Some(interface) = interface {
            let contracts: Vec<_> = self
                .library_members
                .iter()
                .filter(|m| matches!((&m.owner, &interface), (DeclaredType::App(a, _), DeclaredType::App(b, _)) if a == b))
                .map(|m| {
                    (
                        m.name.clone(),
                        self.signatures[&m.symbol].clone(),
                        m.receiver,
                        self.interface_prototypes.get(&m.symbol).cloned(),
                    )
                })
                .collect();
            for (name, contract, receiver, prototype) in contracts {
                let method = implementation.methods().find(|m| m.name().as_str() == name);
                let Some(method) = method else {
                    if prototype
                        .as_ref()
                        .and_then(|node| node.cast::<FnItem<'_>>())
                        .is_none_or(|method| method.try_body().is_none())
                    {
                        self.error(
                            implementation.span(),
                            format!("missing interface method `{name}`"),
                        );
                    }
                    continue;
                };
                let Some(symbol) = self.function(method.name().span()) else {
                    continue;
                };
                let actual = self.signatures[&symbol].clone();
                let mut substitutions = BTreeMap::new();
                if let DeclaredType::App(identity, args) = &interface {
                    if let Some(self_parameter) = self.interface_self.get(identity) {
                        substitutions.insert(*self_parameter, owner.clone());
                        let template = self
                            .types
                            .values()
                            .find(|t| matches!(t, DeclaredType::App(name, _) if name == identity))
                            .expect("interface template");
                        if let DeclaredType::App(_, parameters) = template {
                            for (parameter, argument) in parameters.iter().zip(args) {
                                if let DeclaredType::Param(id) = parameter {
                                    substitutions.insert(*id, argument.clone());
                                }
                            }
                        }
                    }
                }
                let method_parameters: Vec<_> = contract
                    .type_parameters
                    .iter()
                    .filter(|p| !substitutions.contains_key(p))
                    .copied()
                    .collect();
                let actual_parameters = &actual.type_parameters[impl_parameters.len()..];
                for (from, to) in method_parameters.iter().zip(actual_parameters) {
                    substitutions.insert(*from, DeclaredType::Param(*to));
                }
                fn substitute(
                    ty: &DeclaredType,
                    substitutions: &BTreeMap<TypeParameterId, DeclaredType>,
                ) -> DeclaredType {
                    match ty {
                        DeclaredType::Param(id) => {
                            substitutions.get(id).cloned().unwrap_or_else(|| ty.clone())
                        }
                        DeclaredType::App(name, args) => DeclaredType::App(
                            name.clone(),
                            args.iter().map(|t| substitute(t, substitutions)).collect(),
                        ),
                        DeclaredType::Fn(args, result) => DeclaredType::Fn(
                            args.iter()
                                .map(|p| p.map_type(substitute(&p.ty, substitutions)))
                                .collect(),
                            Box::new(substitute(result, substitutions)),
                        ),
                        _ => ty.clone(),
                    }
                }
                let expected: Vec<_> = contract
                    .parameters
                    .iter()
                    .enumerate()
                    .map(|(i, p)| {
                        p.map_type(
                            if i == 0 && receiver != compose_typeinfo::Receiver::Associated {
                                owner.clone()
                            } else {
                                substitute(&p.ty, &substitutions)
                            },
                        )
                    })
                    .collect();
                let contract_requirement_count = prototype
                    .as_ref()
                    .and_then(|node| node.cast::<FnItem<'_>>())
                    .map_or(0, |method| {
                        method
                            .bounds()
                            .iter()
                            .map(|b| b.requirements().count())
                            .sum()
                    });
                let actual_requirement_count: usize = method
                    .bounds()
                    .iter()
                    .map(|b| b.requirements().count())
                    .sum();
                let expected_bounds: Vec<_> = contract
                    .bounds
                    .iter()
                    .take(contract_requirement_count)
                    .map(|(t, i, m)| {
                        (
                            substitute(t, &substitutions),
                            substitute(i, &substitutions),
                            *m,
                        )
                    })
                    .collect();
                let actual_bounds = &actual.bounds[..actual_requirement_count];
                if expected_bounds.len() != actual_bounds.len()
                    || expected_bounds.iter().any(|b| !actual_bounds.contains(b))
                {
                    self.error(method.span(), "override must preserve its interface requirement scheme; it cannot strengthen a dynamic bound to concrete");
                }
                if DeclaredType::Fn(actual.parameters.clone(), Box::new(actual.result.clone()))
                    != DeclaredType::Fn(
                        expected,
                        Box::new(substitute(&contract.result, &substitutions)),
                    )
                    || actual_parameters.len() != method_parameters.len()
                {
                    self.error(
                        method.span(),
                        "method does not match its interface signature",
                    );
                }
            }
            for method in implementation.methods() {
                let known = self.library_members.iter().any(|m| {
                    matches!((&m.owner, &interface), (DeclaredType::App(a, _), DeclaredType::App(b, _)) if a == b)
                        && m.name == method.name().as_str()
                });
                if !known {
                    self.error(method.span(), "method is not declared by this interface");
                }
            }
        }
    }

    fn collect_method(
        &mut self,
        item: FnItem<'_>,
        impl_parameters: &[TypeParameterId],
        owner: &DeclaredType,
        register: bool,
    ) {
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.function(name.span()) else {
            return;
        };
        self.method_owners.insert(symbol, owner.clone());
        let mut type_parameters = impl_parameters.to_vec();
        for ty in item.type_args().items() {
            match ty.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => {
                    if let Some(id) = self.type_parameter(name.span()) {
                        type_parameters.push(id);
                    }
                }
                _ => {
                    self.error(ty.span(), "generic parameters must be simple names");
                }
            }
        }
        let generics = type_parameters.iter().copied().collect();
        let mut receiver = compose_typeinfo::Receiver::Associated;
        let parameters = item
            .params()
            .children()
            .enumerate()
            .map(|(index, param)| {
                let positional_name = match param.kind() {
                    ParamKind::Pos(Pattern::Single(Expr::Ident(name))) => Some(name),
                    _ => None,
                };
                let is_receiver = index == 0
                    && positional_name.is_some_and(|name| name.as_str() == "self")
                    && param.type_annotation().is_none();
                if is_receiver {
                    receiver = compose_typeinfo::Receiver::Shared;
                    return compose_typeinfo::FunctionParameter::new(None, owner.clone());
                }
                if param.is_ref() || param.name().is_none() {
                    return compose_typeinfo::FunctionParameter::new(
                        None,
                        DeclaredType::Unknown(self.error(
                            param.span(),
                            "only positional value parameters are supported",
                        )),
                    );
                }
                let ty = match param.type_annotation() {
                    Some(ty) => self.annotation_with_self(ty, &generics, Some(owner)),
                    None => self.missing(param, "parameter requires a type annotation"),
                };
                let name = param.name().map(|n| n.as_str().to_owned());
                match param.kind() {
                    ParamKind::Named(_) => {
                        compose_typeinfo::FunctionParameter::optional(name.expect("named"), ty)
                    }
                    _ if param.is_variadic() => {
                        compose_typeinfo::FunctionParameter::variadic(name, ty)
                    }
                    _ => compose_typeinfo::FunctionParameter::new(name, ty),
                }
            })
            .collect::<Vec<_>>();
        if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
            self.error(item.params().span(), message);
        }
        let result = match item.return_type() {
            Some(ty) => self.annotation_with_self(ty, &generics, Some(owner)),
            None => DeclaredType::Unit,
        };
        self.member_public.insert(symbol.symbol(), item.is_public() || matches!(owner, DeclaredType::App(identity, _) if self.interfaces.contains(identity)));
        let duplicate = self
            .library_members
            .iter()
            .any(|member| member.owner == *owner && member.name == name.as_str());
        if register && duplicate {
            self.error(name.span(), "duplicate inherent member");
        } else if register {
            self.library_members.push(Member {
                owner: owner.clone(),
                name: name.as_str().to_owned(),
                symbol,
                receiver,
            });
        }
        let bounds = self.bounds_with_self(item.bounds(), &generics, Some(owner));
        self.signatures.insert(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
                bounds,
            },
        );
    }
}

fn functions<'a>(node: &'a SyntaxNode, out: &mut Vec<FnItem<'a>>) {
    if node.cast::<ImplBlock<'_>>().is_some() || node.cast::<InterfaceDecl<'_>>().is_some() {
        return;
    }
    if let Some(item) = node.cast() {
        out.push(item);
    }
    for child in node.children() {
        functions(child, out);
    }
}

fn implementations<'a>(node: &'a SyntaxNode, out: &mut Vec<ImplBlock<'a>>) {
    if let Some(implementation) = node.cast() {
        out.push(implementation);
        return;
    }
    for child in node.children() {
        implementations(child, out);
    }
}

fn classes<'a>(node: &'a SyntaxNode, out: &mut Vec<ClassDecl<'a>>) {
    if let Some(class) = node.cast() {
        out.push(class);
    }
    for child in node.children() {
        classes(child, out);
    }
}

/// Parse through the world's Source, resolve names, collect signatures, then
/// check independent bodies. Does not print or execute the program.
///
/// # Errors
/// Returns the world's file error if the entry source cannot be loaded.
pub fn check_file(world: &dyn World) -> FileResult<FileCheckResult> {
    check_sources(world, None)
}

/// Statically check the full declared tree without executing any module code.
pub fn check_program(
    world: &dyn World,
    graph: &compose_project::ModuleGraph,
) -> FileResult<FileCheckResult> {
    check_sources(world, Some(graph))
}

fn check_sources(
    world: &dyn World,
    graph: Option<&compose_project::ModuleGraph>,
) -> FileResult<FileCheckResult> {
    let source = match graph {
        Some(graph) => graph.modules[0].source.clone(),
        None => world.source(world.entry_point())?,
    };
    let sources: Vec<_> = match graph {
        Some(graph) => {
            let mut seen = BTreeSet::new();
            graph
                .modules
                .iter()
                .filter(|module| seen.insert(module.source.id()))
                .map(|module| module.source.clone())
                .collect()
        }
        None => vec![source.clone()],
    };
    let mut ids = ExprIdTable::new();
    for source in &sources {
        ids.visit_node(source.root_node());
    }
    let mut resolver = NameResolver::new(&ids, world);
    resolver.set_emit_diagnostics(false);

    let registry = &world.library().type_info;
    let mut types = BTreeMap::new();
    let mut signatures = BTreeMap::new();
    let mut library_members = Vec::new();
    let mut native_self = std::collections::HashMap::new();

    let lift = |ty: &compose_typeinfo::semantic::DeclaredType| {
        ty.map_leaves(&mut |v| match *v {}, &mut |e| match *e {})
    };
    let signature = |s: &compose_typeinfo::CallableSignature| DeclaredSignature {
        type_parameters: s.type_parameters.iter().map(|p| p.id).collect(),
        parameters: s
            .parameters
            .iter()
            .map(|parameter| parameter.map_type(lift(&parameter.ty)))
            .collect(),
        result: lift(&s.result),
        bounds: s
            .bounds
            .iter()
            .map(|(ty, interface, mode)| (lift(ty), lift(interface), *mode))
            .collect(),
    };

    for (name, registered) in registry.types() {
        let symbol = resolver.register_builtin(name, SymbolKind::Type);
        types.insert(symbol, lift(registered.ty()));
        for method in &registered.definition().methods {
            for (subject, interface, _) in &method.signature.bounds {
                if let (
                    compose_typeinfo::TypeExpr::Param(parameter),
                    compose_typeinfo::TypeExpr::App(identity, _),
                ) = (subject, interface)
                {
                    if identity == &registered.definition().identity {
                        native_self.insert(identity.clone(), *parameter);
                    }
                }
            }
            for parameter in &method.signature.type_parameters {
                resolver.register_native_parameter(parameter.id, &parameter.name);
            }
            let symbol = resolver.register_builtin_member(&format!("{name}::{}", method.name));
            signatures.insert(symbol, signature(&method.signature));
            library_members.push(Member {
                owner: lift(registered.ty()),
                name: method.name.clone(),
                symbol,
                receiver: method.receiver,
            });
        }
    }

    for (name, declared) in registry.functions() {
        for parameter in &declared.type_parameters {
            resolver.register_native_parameter(parameter.id, &parameter.name);
        }
        let symbol = resolver.register_builtin_function(name);
        signatures.insert(symbol, signature(declared));
    }

    // These language primitives remain available even with an empty library.
    for (name, ty) in [
        ("Int", DeclaredType::Int),
        ("int", DeclaredType::Int),
        ("Bool", DeclaredType::Bool),
        ("bool", DeclaredType::Bool),
        ("String", DeclaredType::Str),
        ("Unit", DeclaredType::Unit),
        ("unit", DeclaredType::Unit),
    ] {
        types.insert(resolver.register_builtin(name, SymbolKind::Type), ty);
    }
    let resolution = match graph {
        Some(graph) => resolver.resolve_program(graph),
        None => resolver.resolve(),
    };
    let mut checker = Checker {
        ordinary_bound_sites: Vec::new(),
        implementation_members: Default::default(),
        interface_requirements: Default::default(),
        operator_dispatch: BTreeMap::new(),
        method_owners: BTreeMap::new(),
        implementation_sources: BTreeMap::new(),
        member_public: BTreeMap::new(),
        interface_prototypes: BTreeMap::new(),
        interface_methods: std::collections::HashMap::new(),
        interface_self: native_self,
        interfaces: registry
            .types()
            .filter(|(_, t)| {
                matches!(
                    t.definition().kind,
                    compose_typeinfo::DefinitionKind::Interface
                )
            })
            .map(|(_, t)| t.definition().identity.clone())
            .collect(),
        library_interfaces: registry
            .types()
            .filter(|(_, t)| {
                matches!(
                    t.definition().kind,
                    compose_typeinfo::DefinitionKind::Interface
                )
            })
            .map(|(_, t)| t.definition().identity.clone())
            .collect(),
        implementations: registry
            .implementations()
            .iter()
            .map(|i| compose_typeinfo::InterfaceImplementation {
                interface: lift(&i.interface),
                target: lift(&i.target),
                bounds: i
                    .bounds
                    .iter()
                    .map(|(t, i, mode)| (lift(t), lift(i), *mode))
                    .collect(),
            })
            .collect(),
        ids: &ids,
        resolution: &resolution,
        types,
        classes: BTreeMap::new(),
        library_members,
        vector: registry.vector().cloned(),
        signatures,
        members: BTreeMap::new(),
        member_types: BTreeMap::new(),
        errors: IdStore::new(SessionId::default()),
        roots: BTreeMap::new(),
        warnings: sources
            .iter()
            .flat_map(|source| source.warnings())
            .map(Into::into)
            .collect(),
    };
    for error in sources
        .iter()
        .flat_map(|source| source.root_node().errors())
    {
        let span = error.span;
        let cause = checker.errors.push(error.into());
        if let Some(id) = ids.get_expr_id(span) {
            checker.roots.insert(id, cause);
        }
    }
    // Syntax/project discovery lands before declaration linking. The legacy
    // single-file checker must not silently accept imports/modules it ignores.
    fn reject_unlinked_items(node: &SyntaxNode, checker: &mut Checker<'_>) {
        if matches!(
            node.kind(),
            compose_syntax::SyntaxKind::ModuleDecl | compose_syntax::SyntaxKind::UseDecl
        ) {
            checker.error(node.span(), "module/import declarations require program linking; single-file checking does not support them yet");
        }
        for child in node.children() {
            reject_unlinked_items(child, checker);
        }
    }
    if graph.is_none() {
        reject_unlinked_items(source.root_node(), &mut checker);
    }
    for error in &resolution.sink.errors {
        let cause = checker.errors.push(error.clone());
        if let Some(id) = ids.get_expr_id(error.span) {
            checker.roots.insert(id, cause);
        }
    }
    for unresolved in &resolution.unresolved_symbols {
        if let Some(span) = ids.get_span(unresolved.expr_id) {
            let cause = checker.error(span, format!("unresolved symbol `{}`", unresolved.name));
            checker.roots.insert(unresolved.expr_id, cause);
        }
    }

    let mut items = Vec::new();
    fn interfaces<'a>(node: &'a SyntaxNode, out: &mut Vec<InterfaceDecl<'a>>) {
        if let Some(item) = node.cast() {
            out.push(item);
            return;
        }
        for child in node.children() {
            interfaces(child, out);
        }
    }
    let mut interface_items = Vec::new();
    for source in &sources {
        interfaces(source.root_node(), &mut interface_items);
    }
    for item in &interface_items {
        checker.declare_interface(*item);
    }
    for source in &sources {
        functions(source.root_node(), &mut items);
    }
    let mut class_items = Vec::new();
    for source in &sources {
        classes(source.root_node(), &mut class_items);
    }
    for class in &class_items {
        checker.declare_class(*class);
    }
    for class in class_items {
        checker.define_class(class);
    }
    for item in &interface_items {
        checker.define_interface(*item);
    }
    for item in &items {
        checker.collect(*item);
    }
    let mut impl_items = Vec::new();
    for source in &sources {
        implementations(source.root_node(), &mut impl_items);
    }
    for implementation in &impl_items {
        checker.collect_impl(*implementation);
    }
    let interface_templates: Vec<_> = checker
        .types
        .values()
        .filter(|ty| {
            matches!(
                ty,
                DeclaredType::App(identity, _) if checker.interfaces.contains(identity)
            )
        })
        .cloned()
        .collect();
    for conflict in compose_typeinfo::coherence::reserved_conflicts(
        interface_templates,
        &checker.implementations,
    ) {
        let message = match conflict {
            compose_typeinfo::coherence::ReservedConflict::Proven(interface) => format!(
                "implementation graph derives a concrete implementation of `{interface}` for its own existential; this pair is reserved for dynamic forwarding"
            ),
            compose_typeinfo::coherence::ReservedConflict::Unverified(interface) => format!(
                "coherence could not be established for `{interface}`: reserved-witness analysis exhausted its supported search"
            ),
        };
        checker.error(
            impl_items
                .last()
                .map_or(source.root_node().span(), |i| i.span()),
            message,
        );
    }

    if let Some(graph) = graph {
        let mains: Vec<_> = graph.modules[0]
            .body_node()
            .children()
            .filter_map(SyntaxNode::cast::<FnItem<'_>>)
            .filter(|item| item.try_name().is_some_and(|name| name.as_str() == "main"))
            .collect();
        if mains.len() != 1 {
            checker.error(
                graph.modules[0].body,
                "executable requires exactly one root-level `fn main`",
            );
        } else {
            let main = mains[0];
            if main.type_args().items().next().is_some() {
                checker.error(main.span(), "`main` must not be generic");
            }
            if main.params().children().next().is_some() {
                checker.error(main.params().span(), "`main` must have no parameters");
            }
            if let Some(signature) = main
                .try_name()
                .and_then(|name| checker.function(name.span()))
                .and_then(|symbol| checker.signatures.get(&symbol))
            {
                if !matches!(
                    signature.result,
                    DeclaredType::Unit | DeclaredType::Never | DeclaredType::Unknown(_)
                ) {
                    checker.error(main.span(), "`main` must return `()` or `!`");
                }
            }
        }
    }

    let mut bodies = BTreeMap::new();
    // Validate declaration applications even when there is no executable body or call.
    use crate::declared::LowerDeclared;
    let mut declaration_diagnostics = Vec::new();
    let declaration_sets: Vec<_> = checker
        .signatures
        .iter()
        .filter_map(|(symbol, signature)| {
            let span = resolution
                .symbol_table
                .get(*symbol)?
                .metadata()
                .symbol_origin
                .expr_id()
                .and_then(|id| ids.get_span(id))?;
            let types = signature
                .parameters
                .iter()
                .map(|p| p.ty.clone())
                .chain(std::iter::once(signature.result.clone()))
                .collect::<Vec<_>>();
            Some((span, types, signature.bounds.clone(), true))
        })
        .chain(
            checker
                .classes
                .values()
                .flat_map(|class| class.fields.iter())
                .filter_map(|field| {
                    let span = resolution
                        .symbol_table
                        .get(field.symbol)?
                        .metadata()
                        .symbol_origin
                        .expr_id()
                        .and_then(|id| ids.get_span(id))?;
                    Some((span, vec![field.ty.clone()], vec![], true))
                }),
        )
        .chain(checker.implementation_sources.iter().map(|(span, index)| {
            let implementation = &checker.implementations[*index];
            (
                *span,
                vec![
                    implementation.target.clone(),
                    implementation.interface.clone(),
                ],
                implementation.bounds.clone(),
                false,
            )
        }))
        .collect();
    for (span, types, bounds, existential_uses) in declaration_sets {
        let mut solver = crate::TypeResolver::new();
        solver.interfaces(checker.interfaces.clone(), checker.implementations.clone());
        solver.interface_requirements = checker.interface_requirements.clone();
        let origin = checker.origin(span, OriginKind::Annotation);
        for (subject, interface, mode) in &bounds {
            let subject = subject.lower(&mut solver, &origin, &BTreeMap::new());
            let interface = interface.lower(&mut solver, &origin, &BTreeMap::new());
            solver.assume_bound(subject, interface, *mode);
        }
        for ty in types {
            if existential_uses {
                checker.warn_existential(&ty, span);
            }
            ty.lower(&mut solver, &origin, &BTreeMap::new());
        }
        declaration_diagnostics.extend(solver.finish().diagnostics.iter().cloned());
    }
    if let Some(graph) = graph {
        for module in &graph.modules {
            crate::body::check_module(&mut checker, module.body_node(), &mut bodies);
        }
    } else {
        crate::body::check_module(&mut checker, source.root_node(), &mut bodies);
    }
    for item in items {
        crate::body::check_function(&mut checker, item, &mut bodies);
    }
    for interface in interface_items {
        for method in interface.methods() {
            crate::body::check_function(&mut checker, method, &mut bodies);
        }
    }
    for implementation in impl_items {
        for method in implementation.methods() {
            crate::body::check_function(&mut checker, method, &mut bodies);
        }
    }
    let mut diagnostics: BTreeMap<_, _> = checker
        .errors
        .iter()
        .map(|(id, d)| (id, CheckDiagnostic::Frontend(d.clone())))
        .collect();
    for body in bodies.values() {
        diagnostics.extend(
            body.diagnostics
                .iter()
                .map(|d| (d.id, CheckDiagnostic::Typing(d.clone()))),
        );
    }
    diagnostics.extend(
        declaration_diagnostics
            .into_iter()
            .map(|d| (d.id, CheckDiagnostic::Typing(d))),
    );
    let signatures = checker.signatures;
    let mut interface_dispatch: BTreeMap<_, _> = checker
        .members
        .iter()
        .filter_map(|(expr, symbol)| {
            let member = checker
                .library_members
                .iter()
                .find(|member| member.symbol.symbol() == *symbol)?;
            let DeclaredType::App(interface, _) = &member.owner else {
                return None;
            };
            checker
                .interfaces
                .contains(interface)
                .then(|| (*expr, interface.clone()))
        })
        .collect();
    interface_dispatch.extend(checker.operator_dispatch);
    let members = checker.members;
    let member_types = checker.member_types;
    let policy = world.diagnostic_policy();
    let warnings = checker
        .warnings
        .into_iter()
        .filter(|warning| policy.allows(warning))
        .collect();
    Ok(FileCheckResult {
        ordinary_bound_sites: checker.ordinary_bound_sites,
        implementation_members: checker.implementation_members,
        prelude_interfaces: checker.library_interfaces,
        declared_members: checker.library_members,
        interface_self: checker.interface_self,
        type_templates: checker.types,
        implementations: checker.implementations,
        implementation_sources: checker.implementation_sources,
        interface_dispatch,
        expression_ids: ids,
        resolution,
        signatures,
        members,
        member_types,
        bodies,
        diagnostics,
        warnings,
    })
}
