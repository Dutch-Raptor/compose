//! File orchestration, declaration collection and diagnostic ownership.
mod associated;
mod binders;
mod declarations;
mod report;
pub use report::{FileCheckResult, FileDeclarations, FileDiagnostics, FileExpressions, FileSource};
mod interfaces;
mod library;
use library::register_library_declarations;
mod messages;
mod selections;

use crate::{
    DeclaredSignature, DeclaredType, DiagnosticId, Origin, OriginKind, TypeDiagnostic, TypingResult,
};
use compose_library::diag::FileResult;
use compose_library::{SourceDiagnostic, World};
use compose_resolve::symbol::{FieldSymbol, FunctionSymbol, SymbolKey, SymbolKind};
use compose_resolve::{ExprId, ExprIdTable, NameResolver, ResolutionResult, SymbolId};
use compose_syntax::ast::ty::Type as AstType;
use compose_syntax::ast::{
    AstNode, ClassDecl, Expr, ExtensionDecl, FnItem, ImplBlock, InterfaceDecl, ParamKind, Pattern,
};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::semantic::AssociatedBinding;
use compose_typeinfo::{FieldId, FieldSlot, FunctionId, ImplementationId, TypeParameterId};
use declarations::DeclarationState;
use interfaces::{InterfaceCollector, InterfaceDeclarations, InterfaceView};
use messages::DiagnosticState;
use selections::ExpressionState;
use std::collections::{BTreeMap, BTreeSet};

/// A structured file error. Solver errors retain constraint provenance until rendering.
#[derive(Debug, Clone)]
pub enum CheckDiagnostic {
    /// Parse, resolution, annotation or unsupported-feature failure.
    Frontend(SourceDiagnostic),
    /// Constraint failure or completeness error from a body solver.
    Typing(Box<TypeDiagnostic>),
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

/// Checker-owned output that does not retain the borrowed source index.
struct FileAnalysis {
    declarations: FileDeclarations,
    expressions: FileExpressions,
    diagnostics: FileDiagnostics,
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

/// Declaration-order storage contract for one source class.
///
/// Backends may choose a physical representation, but field slot numbers are
/// assigned here so every lowering phase observes the same logical layout.
#[derive(Debug, Clone)]
pub struct ClassLayout {
    /// Generic class type whose arguments are its declaration binders.
    pub ty: DeclaredType,
    /// Class binders in declaration order.
    pub type_parameters: Vec<TypeParameterId>,
    /// Fields in logical slot order.
    pub fields: Vec<ClassFieldLayout>,
}

/// One logical field slot in a source class layout.
#[derive(Debug, Clone)]
pub struct ClassFieldLayout {
    /// Resolved declaration identity used by member selections.
    pub id: FieldId,
    /// Authored field name retained for diagnostics and textual IR.
    pub name: String,
    /// Zero-based slot within the owning [`ClassLayout`].
    pub slot: FieldSlot,
    /// Field type expressed in the owning class's generic binders.
    pub ty: DeclaredType,
}

impl ClassLayout {
    fn from_source(class: &SourceClass) -> Self {
        Self {
            ty: class.ty.clone(),
            type_parameters: class.parameters.clone(),
            fields: class
                .fields
                .iter()
                .enumerate()
                .map(|(index, field)| ClassFieldLayout {
                    id: field.symbol,
                    name: field.name.clone(),
                    slot: FieldSlot::from_index(index),
                    ty: field.ty.clone(),
                })
                .collect(),
        }
    }
}

/// Reports whether the interface named `identity` is in lexical scope at `span`.
///
/// The nearest binding of each spelling shadows outer bindings, including a prelude interface
/// with the same display name; an unshadowed prelude interface is always in scope.
fn interface_visible(
    resolution: &ResolutionResult,
    types: &BTreeMap<SymbolId, DeclaredType>,
    prelude: &std::collections::HashSet<compose_typeinfo::TypeName>,
    identity: &compose_typeinfo::TypeName,
    span: Span,
) -> bool {
    let mut names = BTreeSet::new();
    let scopes = resolution.scope_at(span).into_iter();
    for scope in scopes.flat_map(|scope| resolution.scope_chain(scope)) {
        for (name, symbol) in scope.bindings() {
            if names.insert(name.to_owned())
                && matches!(
                    types.get(&resolution.symbol_table().canonical(symbol)),
                    Some(DeclaredType::App(candidate, _)) if candidate == identity
                )
            {
                return true;
            }
        }
    }
    prelude.contains(identity) && !names.contains(&identity.to_string())
}

/// Reports whether `symbol` is bound, unshadowed, in the lexical scope at `span`.
///
/// Only symbols introduced in the accessing module qualify.
fn symbol_visible(resolution: &ResolutionResult, symbol: SymbolId, span: Span) -> bool {
    let Some(scope) = resolution.scope_at(span) else {
        return false;
    };
    if resolution
        .symbol_table()
        .get(symbol)
        .is_none_or(|provider| provider.module_id != scope.module())
    {
        return false;
    }
    let canonical = resolution.symbol_table().canonical(symbol);
    let mut names = BTreeSet::new();
    resolution.scope_chain(scope).any(|scope| {
        scope.bindings().any(|(name, candidate)| {
            names.insert(name.to_owned())
                && resolution.symbol_table().canonical(candidate) == canonical
        })
    })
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
    /// Visible provider required when lookup obtains this callable from a named extension.
    pub extension: Option<SymbolId>,
}

#[derive(Clone)]
pub(crate) struct SourceField {
    pub name: String,
    pub symbol: FieldId,
    pub ty: DeclaredType,
    #[allow(
        dead_code,
        reason = "field visibility remains part of the collected class contract before access checks consume it"
    )]
    pub public: bool,
}

#[derive(Clone)]
pub(crate) struct SourceClass {
    pub identity: compose_typeinfo::TypeName,
    pub parameters: Vec<TypeParameterId>,
    pub ty: DeclaredType,
    pub fields: Vec<SourceField>,
}

/// Portable library declarations needed to begin source checking.
struct LibraryDeclarations {
    /// Library declaring groups; type binders precede method-specific binders.
    binder_groups: Vec<Vec<TypeParameterId>>,
    types: BTreeMap<SymbolId, DeclaredType>,
    signatures: BTreeMap<FunctionId, DeclaredSignature>,
    members: Vec<Member>,
    interface_self: std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId>,
    interfaces: std::collections::HashSet<compose_typeinfo::TypeName>,
    implementations: Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>>,
    vector: Option<compose_typeinfo::TypeName>,
}

/// Syntax identities and name-resolution facts shared by every checked body.
pub(crate) struct CheckerSource<'a> {
    /// Syntax identities assigned before checking begins.
    pub(crate) ids: &'a ExprIdTable,
    /// Name-resolution result for the same syntax snapshot.
    pub(crate) resolution: &'a ResolutionResult,
}

/// Declaration indexes transferred together after collection completes.
struct DeclarationOutput {
    binders: BTreeMap<TypeParameterId, crate::GenericBinder>,
    types: BTreeMap<SymbolId, DeclaredType>,
    members: Vec<Member>,
    signatures: BTreeMap<FunctionId, DeclaredSignature>,
    member_types: BTreeMap<FieldId, DeclaredType>,
    class_layouts: Vec<ClassLayout>,
}

struct ImplementationHeader {
    parameters: Vec<TypeParameterId>,
    bounds: Vec<crate::solver::DeclaredBound>,
    owner: DeclaredType,
    interface: Option<DeclaredType>,
}

struct ExtensionHeader {
    parameters: Vec<TypeParameterId>,
    bounds: Vec<crate::solver::DeclaredBound>,
    owner: DeclaredType,
}

#[derive(Clone, Copy)]
enum MemberRegistration {
    None,
    Inherent,
    Extension(SymbolId),
}

struct InterfaceOverride<'a> {
    implementation_parameters: &'a [TypeParameterId],
    owner: &'a DeclaredType,
    interface: &'a DeclaredType,
    contract: &'a DeclaredSignature,
    receiver: compose_typeinfo::Receiver,
    prototype: Option<&'a SyntaxNode>,
}

fn declared_type_mentions(ty: &DeclaredType, binder: TypeParameterId) -> bool {
    match ty {
        DeclaredType::Param(id) => *id == binder,
        DeclaredType::App(_, arguments) => arguments
            .iter()
            .any(|argument| declared_type_mentions(argument, binder)),
        DeclaredType::Fn(parameters, result) => {
            parameters
                .iter()
                .any(|parameter| declared_type_mentions(&parameter.ty, binder))
                || declared_type_mentions(result, binder)
        }
        _ => false,
    }
}

/// Returns why `annotation` cannot lower, if its outermost form binds associated types
/// outside a bound. Nested annotations are reported as they lower.
pub(crate) fn unsupported_associated_syntax(annotation: AstType<'_>) -> Option<&'static str> {
    annotation
        .args()
        .is_some_and(|arguments| arguments.bindings().next().is_some())
        .then_some("associated type bindings on interface values are not supported yet")
}

/// Reports whether a declared type contains an associated type projection.
fn declared_type_has_projection(ty: &DeclaredType) -> bool {
    match ty {
        DeclaredType::Projection(_) => true,
        DeclaredType::App(_, arguments) => arguments.iter().any(declared_type_has_projection),
        DeclaredType::Fn(parameters, result) => {
            parameters
                .iter()
                .any(|parameter| declared_type_has_projection(&parameter.ty))
                || declared_type_has_projection(result)
        }
        _ => false,
    }
}

/// `constrained_declaration_parameters` returns parameters connected to header types through
/// bounds.
fn constrained_declaration_parameters<'a>(
    anchors: impl IntoIterator<Item = &'a DeclaredType>,
    bounds: &[crate::solver::DeclaredBound],
    parameters: &[TypeParameterId],
) -> BTreeSet<TypeParameterId> {
    let anchors: Vec<_> = anchors.into_iter().collect();
    let mut constrained: BTreeSet<_> = parameters
        .iter()
        .copied()
        .filter(|parameter| {
            anchors
                .iter()
                .any(|anchor| declared_type_mentions(anchor, *parameter))
        })
        .collect();

    loop {
        let previous_len = constrained.len();
        for (subject, interface, _) in bounds {
            let mentions = |parameter| {
                declared_type_mentions(subject, parameter)
                    || declared_type_mentions(interface, parameter)
            };
            if constrained.iter().copied().any(mentions) {
                constrained.extend(
                    parameters
                        .iter()
                        .copied()
                        .filter(|parameter| mentions(*parameter)),
                );
            }
        }
        if constrained.len() == previous_len {
            return constrained;
        }
    }
}

fn self_type_position(node: &SyntaxNode) -> Option<Span> {
    if node
        .cast::<compose_syntax::ast::Ident<'_>>()
        .is_some_and(|ident| ident.as_str() == "Self")
    {
        return Some(node.span());
    }
    node.children().find_map(self_type_position)
}

fn has_uncovered_parameter(ty: &DeclaredType) -> bool {
    match ty {
        DeclaredType::Param(_) => true,
        DeclaredType::Fn(parameters, result) => {
            parameters
                .iter()
                .any(|parameter| has_uncovered_parameter(&parameter.ty))
                || has_uncovered_parameter(result)
        }
        _ => false,
    }
}

fn substitute_declared_type(
    ty: &DeclaredType,
    substitutions: &BTreeMap<TypeParameterId, DeclaredType>,
) -> DeclaredType {
    match ty {
        DeclaredType::Param(id) => substitutions.get(id).cloned().unwrap_or_else(|| ty.clone()),
        DeclaredType::App(name, arguments) => DeclaredType::App(
            name.clone(),
            arguments
                .iter()
                .map(|argument| substitute_declared_type(argument, substitutions))
                .collect(),
        ),
        DeclaredType::Fn(parameters, result) => DeclaredType::Fn(
            parameters
                .iter()
                .map(|parameter| {
                    parameter.map_type(substitute_declared_type(&parameter.ty, substitutions))
                })
                .collect(),
            Box::new(substitute_declared_type(result, substitutions)),
        ),
        DeclaredType::Projection(projection) => DeclaredType::Projection(Box::new(
            projection.map(|component| substitute_declared_type(component, substitutions)),
        )),
        _ => ty.clone(),
    }
}

/// `Checker` retains file state whose interface type determines the available operations.
///
/// Collection consumes `Checker<InterfaceCollector>` to produce the default
/// `Checker<InterfaceDeclarations>` before any body solver can be created.
/// Every body owns its inference state; only declaration contracts are shared.
pub(crate) struct Checker<'a, Interfaces = InterfaceDeclarations> {
    /// Syntax identities and resolved names shared by later checking stages.
    pub(crate) source: CheckerSource<'a>,
    /// Portable declarations collected before checking executable bodies.
    pub(crate) declarations: DeclarationState,
    /// Interface contracts under collection or completed for body checking.
    pub(crate) interface: Interfaces,
    /// Expression selections accumulated while checking bodies.
    pub(crate) expressions: ExpressionState,
    /// File-owned diagnostics and their recovery identities.
    pub(crate) diagnostics: DiagnosticState,
}

impl<'a> Checker<'a, InterfaceCollector> {
    /// `new` starts declaration collection from resolved names and library contracts.
    fn new(
        ids: &'a ExprIdTable,
        resolution: &'a ResolutionResult,
        library: &LibraryDeclarations,
        warnings: Vec<SourceDiagnostic>,
    ) -> Self {
        Self {
            source: CheckerSource { ids, resolution },
            declarations: DeclarationState::new(library),
            interface: InterfaceCollector::new(library),
            expressions: ExpressionState::default(),
            diagnostics: DiagnosticState::new(warnings),
        }
    }

    /// `finish_declarations` completes collection before declaration validation and body checking.
    ///
    /// Existing diagnostics and recovery types survive the transition; completion
    /// makes contracts available and does not certify that declarations are valid.
    fn finish_declarations(self) -> Checker<'a> {
        Checker {
            source: self.source,
            declarations: self.declarations,
            interface: self.interface.finish(),
            expressions: self.expressions,
            diagnostics: self.diagnostics,
        }
    }
}

impl Checker<'_> {
    /// `new_solver` creates an isolated solver with this file's completed interface declarations.
    pub(crate) fn new_solver(&self) -> crate::TypeResolver {
        self.interface.new_solver()
    }
}

impl<Interfaces> Checker<'_, Interfaces> {
    /// Retains a complete frontend diagnostic and returns its recovery identity.
    pub(crate) fn add_diagnostic(&mut self, diagnostic: SourceDiagnostic) -> DiagnosticId {
        self.diagnostics.record(diagnostic)
    }
}

impl Checker<'_> {
    pub(crate) fn warn_existential(&mut self, ty: &DeclaredType, span: Span) {
        match ty {
            DeclaredType::App(identity, arguments) => {
                if self.interface.contains(identity) && !self.has_dynamic_member(identity) {
                    let code = &compose_error_codes::W0002_EMPTY_DYNAMIC_SURFACE;
                    self.diagnostics.warn(
                        SourceDiagnostic::warning(span, format!(
                            "`{ty}` has no dynamic members; an existential value guarantees only its dynamic members"
                        )).with_code(code),
                    );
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
        self.declarations.members().any(|member| {
            let owned_by_interface = matches!(
                &member.owner,
                DeclaredType::App(owner, _) if owner == identity
            );
            let requires_concrete_evidence = self
                .declarations
                .signature(member.symbol)
                .expect("declared callable")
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
            self.source.resolution,
            self.declarations.types(),
            self.interface.prelude(),
            identity,
            span,
        )
    }

    pub(crate) fn extension_visible(&self, extension: SymbolId, span: Span) -> bool {
        symbol_visible(self.source.resolution, extension, span)
    }
}

impl<Interfaces> Checker<'_, Interfaces> {
    pub(crate) fn check_member_access<K: SymbolKey>(&mut self, symbol: K, span: Span) {
        if self
            .declarations
            .member_public(symbol.symbol())
            .unwrap_or(true)
        {
            return;
        }
        if !self
            .source
            .resolution
            .private_access_allowed(symbol.symbol(), span)
        {
            self.error(
                span,
                "member is private to its defining module and descendants",
            );
        }
    }
}

impl Checker<'_, InterfaceCollector> {
    /// Lowers bounds of a declaration whose signature cannot carry associated bindings.
    fn bounds(
        &mut self,
        bounds: Vec<compose_syntax::ast::Bound<'_>>,
        generics: &BTreeSet<TypeParameterId>,
    ) -> Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)> {
        self.bounds_with_self(bounds, generics, None, None)
    }

    /// Lowers bounds in source order, recording each binder's interfaces for shorthand
    /// projections in later bounds and annotations.
    ///
    /// Associated bindings such as `Item = Int` are appended to `bindings`; a declaration
    /// that supplies no destination reports them as unsupported.
    fn bounds_with_self(
        &mut self,
        bounds: Vec<compose_syntax::ast::Bound<'_>>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
        mut bindings: Option<&mut Vec<AssociatedBinding<DeclaredType>>>,
    ) -> Vec<(DeclaredType, DeclaredType, compose_typeinfo::EvidenceMode)> {
        let mut result = Vec::new();
        for bound in bounds {
            let name = bound.subject();
            let subject = self.named_annotation(&name, name, None, generics, self_ty);
            for requirement in bound.requirements() {
                let interface = requirement.interface;
                // Bindings are equalities on the bound, not interface arguments.
                let lowered = match interface {
                    AstType::Named(named) => self.named_annotation(
                        &interface,
                        named.ident(),
                        named.args(),
                        generics,
                        self_ty,
                    ),
                    _ => self.annotation_with_self(interface, generics, self_ty),
                };
                match lowered {
                    DeclaredType::App(name, args) if self.interface.contains(&name) => {
                        for binding in interface
                            .args()
                            .into_iter()
                            .flat_map(compose_syntax::ast::ty::TypeArgs::bindings)
                        {
                            self.bound_binding(
                                binding,
                                &subject,
                                (&name, &args),
                                (generics, self_ty),
                                bindings.as_deref_mut(),
                            );
                        }
                        let applied = DeclaredType::App(name, args);
                        if let DeclaredType::Param(parameter) = subject {
                            self.declarations
                                .associated_mut()
                                .bound(parameter, applied.clone());
                        }
                        if !requirement.is_concrete {
                            self.diagnostics.ordinary_bound(
                                subject.clone(),
                                applied.clone(),
                                interface.span(),
                            );
                        }
                        result.push((
                            subject.clone(),
                            applied,
                            if requirement.is_concrete {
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

    /// Lowers one `Member = Type` binding of the bound `subject: interface<arguments>`.
    fn bound_binding(
        &mut self,
        binding: compose_syntax::ast::ty::AssociatedTypeBinding<'_>,
        subject: &DeclaredType,
        (interface, arguments): (&compose_typeinfo::TypeName, &[DeclaredType]),
        (generics, self_ty): (&BTreeSet<TypeParameterId>, Option<&DeclaredType>),
        bindings: Option<&mut Vec<AssociatedBinding<DeclaredType>>>,
    ) {
        let Some(bindings) = bindings else {
            self.error(
                binding.span(),
                "associated type bindings are only supported in function and method bounds",
            );
            return;
        };
        let name = binding.name();
        let Some(member) = self
            .declarations
            .associated()
            .member(interface, name.as_str())
        else {
            self.error(
                name.span(),
                format!("unknown associated type `{}`", name.as_str()),
            );
            return;
        };
        let ty = self.annotation_with_self(binding.ty(), generics, self_ty);
        if bindings.iter().any(|existing| {
            existing.projection.target == *subject
                && existing.projection.interface == *interface
                && existing.projection.member == member
        }) {
            self.error(
                name.span(),
                format!(
                    "associated type `{}` is bound more than once",
                    name.as_str()
                ),
            );
            return;
        }
        bindings.push(AssociatedBinding {
            projection: compose_typeinfo::semantic::Projection {
                target: subject.clone(),
                interface: interface.clone(),
                arguments: arguments.to_vec(),
                member,
            },
            ty,
        });
    }

    fn declare_interface(&mut self, item: InterfaceDecl<'_>) {
        let name = item.name();
        let Some(symbol) = self.symbol(name.span()) else {
            return;
        };

        let identity = self.source_identity(symbol);
        let self_parameter = self
            .symbols()
            .type_parameter_id(symbol)
            .expect("interface Self binder");

        self.interface.declare(identity.clone(), self_parameter);

        let parameters: Vec<_> = item
            .type_params()
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeParams::items)
            .filter_map(|ty| self.type_parameter(ty.name().span()))
            .map(DeclaredType::Param)
            .collect();
        let mut binders: Vec<_> = parameters
            .iter()
            .filter_map(|ty| {
                if let DeclaredType::Param(id) = ty {
                    Some(*id)
                } else {
                    None
                }
            })
            .collect();
        binders.push(self_parameter);
        self.declarations.declare_binders(&binders);
        let members = self.associated_declarations(item);
        let associated = self.declarations.associated_mut();
        associated.declare(identity.clone(), members);
        // `Self::Member` inside the interface selects from the interface itself.
        associated.bound(
            self_parameter,
            DeclaredType::App(identity.clone(), parameters.clone()),
        );
        self.declarations
            .declare_type(symbol, DeclaredType::App(identity, parameters));
    }

    /// Collects an interface's associated type declarations, reporting repeated names.
    fn associated_declarations(
        &mut self,
        item: InterfaceDecl<'_>,
    ) -> Vec<associated::AssociatedMember> {
        let mut members: Vec<associated::AssociatedMember> = Vec::new();
        let mut first_spans = BTreeMap::new();
        for declaration in item.associated_types() {
            let Some(name) = declaration.try_name() else {
                continue;
            };
            let Some(id) = self
                .symbol(name.span())
                .and_then(|symbol| self.symbols().associated_type_id(symbol))
            else {
                continue;
            };
            if let Some(first) = first_spans.get(name.as_str()) {
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        name.span(),
                        format!(
                            "associated type `{}` is declared more than once",
                            name.as_str()
                        ),
                    )
                    .with_label(compose_syntax::Label::secondary(
                        *first,
                        "first declared here",
                    )),
                );
                continue;
            }
            first_spans.insert(name.as_str().to_owned(), name.span());
            members.push(associated::AssociatedMember {
                name: name.as_str().to_owned(),
                id,
            });
        }
        members
    }

    fn define_interface(&mut self, item: InterfaceDecl<'_>) {
        let Some(owner) = self
            .symbol(item.name().span())
            .and_then(|s| self.declarations.types().get(&s))
            .cloned()
        else {
            return;
        };
        let DeclaredType::App(identity, arguments) = &owner else {
            return;
        };
        let mut methods = Vec::new();
        let self_parameter = self
            .interface
            .self_parameter(identity)
            .copied()
            .expect("interface Self binder");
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
        let interface_bounds =
            self.bounds_with_self(item.bounds(), &generics, Some(&self_ty), None);
        if interface_bounds
            .iter()
            .any(|(subject, _, _)| *subject == self_ty)
        {
            self.error(item.span(), "bounds on interface Self require superinterface semantics, which are not supported; put the condition on a concrete method instead");
        }
        self.interface.define_requirement(
            identity,
            crate::solver::InterfaceRequirement {
                parameters: parameters
                    .iter()
                    .copied()
                    .filter(|id| *id != self_parameter)
                    .collect(),
                bounds: interface_bounds.clone(),
            },
        );
        for method in item.methods() {
            if let Some(symbol) = self.define_interface_method(
                method,
                &parameters,
                &self_ty,
                &owner,
                &interface_bounds,
                self_parameter,
            ) {
                methods.push((symbol, !method.is_concrete()));
            }
        }
        self.interface.define_methods(identity, methods);
    }

    fn define_interface_method(
        &mut self,
        method: FnItem<'_>,
        parameters: &[TypeParameterId],
        self_ty: &DeclaredType,
        owner: &DeclaredType,
        interface_bounds: &[crate::solver::DeclaredBound],
        self_parameter: TypeParameterId,
    ) -> Option<FunctionId> {
        self.collect_method(method, parameters, self_ty, MemberRegistration::None);
        let symbol = method
            .try_name()
            .and_then(|name| self.function(name.span()))?;
        self.declarations.extend_bounds(
            symbol,
            interface_bounds.iter().cloned().chain(std::iter::once((
                self_ty.clone(),
                owner.clone(),
                if method.is_concrete() {
                    compose_typeinfo::EvidenceMode::Concrete
                } else {
                    compose_typeinfo::EvidenceMode::Dynamic
                },
            ))),
        );
        self.interface
            .record_prototype(symbol, method.to_untyped().clone());
        let associated = !method.params().children().next().is_some_and(|parameter| {
            parameter.name().is_some_and(|name| name.as_str() == "self")
                && parameter.type_annotation().is_none()
        });
        let signature = &self
            .declarations
            .signature(symbol)
            .expect("declared callable");
        let restricted = associated
            || method.type_params().items().next().is_some()
            || !method.bounds().is_empty()
            || signature
                .parameters
                .iter()
                .skip(1)
                .any(|parameter| declared_type_mentions(&parameter.ty, self_parameter))
            || declared_type_mentions(&signature.result, self_parameter);
        if restricted && !method.is_concrete() {
            self.require_concrete_interface_method(method);
        }
        self.declarations.define_interface_member(Member {
            owner: owner.clone(),
            name: method.name().as_str().into(),
            symbol,
            receiver: if associated {
                compose_typeinfo::Receiver::Associated
            } else {
                compose_typeinfo::Receiver::Shared
            },
            extension: None,
        });
        Some(symbol)
    }

    fn require_concrete_interface_method(&mut self, method: FnItem<'_>) {
        let position =
            self_type_position(method.to_untyped()).unwrap_or_else(|| method.name().span());
        let cause = self.error(
            position,
            "this signature requires type-directed dispatch; declare it as `concrete fn`",
        );
        self.diagnostics.label(
            cause,
            compose_syntax::Label::secondary(
                method.name().span(),
                "this member requires static dispatch",
            ),
        );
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
            self.diagnostics.fix(cause, fix.build());
        }
    }
}

impl<'a, Interfaces> Checker<'a, Interfaces> {
    /// Returns the symbol table of this file's name resolution.
    pub(crate) const fn symbols(&self) -> &'a compose_resolve::symbol::SymbolTable {
        self.source.resolution.symbol_table()
    }
}

impl<Interfaces> Checker<'_, Interfaces> {
    /// Look up the identity of an AST node already indexed for this file.
    pub(crate) fn id(&self, span: Span) -> ExprId {
        self.source
            .ids
            .get_expr_id(span)
            .expect("real AST node was indexed")
    }

    /// Attach source identity and span to a new typing requirement.
    pub(crate) fn origin(&self, span: Span, kind: OriginKind) -> Origin {
        Origin::new(self.id(span), span, kind)
    }

    /// Find the resolved symbol for this syntax occurrence.
    ///
    /// A name the parser could not find has a placeholder outside the tree, which has no
    /// identity and so names nothing.
    pub(crate) fn symbol(&self, span: Span) -> Option<SymbolId> {
        self.source
            .resolution
            .expr_to_symbol()
            .get(&self.source.ids.get_expr_id(span)?)
            .map(|symbol| self.symbols().canonical(*symbol))
    }

    pub(crate) fn type_parameter(&self, span: Span) -> Option<TypeParameterId> {
        self.symbols().type_parameter_id(self.symbol(span)?)
    }

    pub(crate) fn function(&self, span: Span) -> Option<FunctionId> {
        self.symbols().function_id(self.symbol(span)?)
    }

    fn field(&self, span: Span) -> Option<FieldId> {
        self.symbols().field_id(self.symbol(span)?)
    }

    /// Names the nominal type declared by `symbol`.
    ///
    /// # Panics
    ///
    /// Panics if `symbol` was not allocated by this checker's resolution.
    fn source_identity(&self, symbol: SymbolId) -> compose_typeinfo::TypeName {
        let name = self
            .source
            .resolution
            .qualified_name(symbol)
            .expect("declared type symbol belongs to the resolution");
        compose_typeinfo::TypeName::new(name)
    }

    /// Allocate a file-owned diagnostic that body solvers can reference.
    pub(crate) fn error(&mut self, span: Span, message: impl Into<String>) -> DiagnosticId {
        self.add_diagnostic(SourceDiagnostic::error(span, message.into()))
    }

    /// Reuse parser-owned failures for missing syntax instead of reporting duplicates.
    pub(crate) fn missing<'a, Node: AstNode<'a>>(
        &mut self,
        node: &Node,
        message: &str,
    ) -> DeclaredType {
        DeclaredType::Unknown(self.syntax_cause(node.to_untyped(), message))
    }

    /// Returns the cause of the first syntax error inside `node`.
    ///
    /// A parser-owned hole keeps its original cause rather than being diagnosed again;
    /// `message` is reported at `node` only if the parser reported nothing there.
    pub(crate) fn syntax_cause(&mut self, node: &SyntaxNode, message: &str) -> DiagnosticId {
        if let Some(cause) = node
            .errors()
            .first()
            .and_then(|e| self.source.ids.get_expr_id(e.span))
            .and_then(|id| self.diagnostics.root(id))
        {
            return *cause;
        }
        self.error(node.span(), message)
    }
}

/// Annotation lowering, shared by declaration collection and body checking.
impl<Interfaces: InterfaceView> Checker<'_, Interfaces> {
    /// Resolve an annotation against library templates and in-scope generic binders.
    pub(crate) fn annotation(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<TypeParameterId>,
    ) -> DeclaredType {
        self.annotation_with_self(annotation, generics, None)
    }

    /// Returns the owner and member of a path naming an unbound member of a type, as in
    /// `T::Item` or `Self::Item`.
    pub(crate) fn path_projection<'a>(
        &self,
        annotation: AstType<'a>,
    ) -> Option<(
        compose_syntax::ast::Ident<'a>,
        compose_syntax::ast::Ident<'a>,
    )> {
        let mut path = annotation.path().rev();
        let (Some(member), Some(owner)) = (path.next(), path.next()) else {
            return None;
        };
        let owner_is_type = owner.as_str() == "Self"
            || self
                .symbol(owner.span())
                .and_then(|owner| self.symbols().get(owner))
                .is_some_and(|owner| owner.symbol_kind == SymbolKind::Type);
        (self.symbol(member.span()).is_none() && owner_is_type).then_some((owner, member))
    }

    pub(crate) fn annotation_with_self(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> DeclaredType {
        if let Some(message) = unsupported_associated_syntax(annotation) {
            return DeclaredType::Unknown(self.error(annotation.span(), message));
        }
        if let Some((owner, member)) = self.path_projection(annotation) {
            return self.shorthand_projection(annotation, owner, member, generics, self_ty);
        }
        match annotation {
            AstType::Projection(projection) => {
                self.qualified_projection(projection, generics, self_ty)
            }
            AstType::Unit(_) => DeclaredType::Unit,
            AstType::Never(_) => DeclaredType::Never,
            AstType::Infer(_) => DeclaredType::Unknown(self.error(
                annotation.span(),
                "inference placeholders are only allowed in local annotations",
            )),
            AstType::Missing(_) => self.missing(&annotation, "missing type annotation"),
            AstType::Function(function) => {
                let parameters = function
                    .parameters()
                    .iter()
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
                    Box::new(match function.result() {
                        Some(ty) => self.annotation_with_self(ty, generics, self_ty),
                        None => self.missing(&annotation, "missing function result type"),
                    }),
                )
            }
            AstType::Named(named) => {
                self.named_annotation(&annotation, named.ident(), named.args(), generics, self_ty)
            }
        }
    }

    /// Lowers the nominal type `name<arguments>` written by `node`, which locates diagnostics.
    fn named_annotation<'a>(
        &mut self,
        node: &impl AstNode<'a>,
        name: compose_syntax::ast::Ident<'a>,
        arguments: Option<compose_syntax::ast::ty::TypeArgs<'a>>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> DeclaredType {
        if name.as_str() == "Self" && arguments.is_none() {
            return self_ty.cloned().unwrap_or_else(|| {
                DeclaredType::Unknown(self.error(node.span(), "Self is only available in an impl"))
            });
        }
        if let Some(cause) = self.diagnostics.root(self.id(name.span())) {
            return DeclaredType::Unknown(*cause);
        }
        let Some(symbol) = self.symbol(name.span()) else {
            return self.missing(node, "unresolved type");
        };
        let args: Vec<_> = arguments
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeArgs::items)
            .map(|ty| self.annotation_with_self(ty, generics, self_ty))
            .collect();
        if args.is_empty()
            && let Some(parameter) = self
                .symbols()
                .type_parameter_id(symbol)
                .filter(|id| generics.contains(id))
        {
            return DeclaredType::Param(parameter);
        }
        if let Some(ty) = self.declarations.types().get(&symbol) {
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
            node.span(),
            "unsupported type, type arguments, or captured generic parameter",
        ))
    }

    /// Lowers `Owner::Member`, selecting the one interface that declares `Member` for `Owner`.
    ///
    /// A binder selects from its recorded bounds; any other owner, such as `Self` in an
    /// implementation, selects from implementations registered for exactly that type.
    fn shorthand_projection<'a>(
        &mut self,
        annotation: AstType<'a>,
        owner: compose_syntax::ast::Ident<'a>,
        member: compose_syntax::ast::Ident<'a>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> DeclaredType {
        let target = self.named_annotation(&owner, owner, None, generics, self_ty);
        if matches!(target, DeclaredType::Unknown(_)) {
            return target;
        }
        let interfaces: Vec<DeclaredType> = match &target {
            DeclaredType::Param(parameter) => {
                self.declarations.associated().bounds(*parameter).to_vec()
            }
            _ => self
                .interface
                .implementation_templates()
                .iter()
                .filter(|implementation| implementation.target == target)
                .map(|implementation| implementation.interface.clone())
                .collect(),
        };
        let mut candidates: Vec<_> = interfaces
            .into_iter()
            .filter_map(|interface| match interface {
                DeclaredType::App(identity, arguments) => self
                    .declarations
                    .associated()
                    .member(&identity, member.as_str())
                    .map(|id| (identity, arguments, id)),
                _ => None,
            })
            .collect();
        let (owner, name, member) = (owner.as_str(), member.as_str(), member.span());
        match candidates.len() {
            1 => {
                let (interface, arguments, id) = candidates.remove(0);
                DeclaredType::Projection(Box::new(compose_typeinfo::semantic::Projection {
                    target,
                    interface,
                    arguments,
                    member: id,
                }))
            }
            0 => DeclaredType::Unknown(
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        member,
                        format!("`{owner}` has no associated type `{name}`"),
                    )
                    .with_hint(format!(
                        "bound `{owner}` by an interface that declares `{name}`"
                    )),
                ),
            ),
            count => DeclaredType::Unknown(
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        annotation.span(),
                        format!("ambiguous associated type `{name}`"),
                    )
                    .with_label_message(format!("{count} interfaces of `{owner}` declare `{name}`"))
                    .with_hint(format!(
                        "qualify the interface, as in `<{owner} as Interface>::{name}`"
                    )),
                ),
            ),
        }
    }

    /// Lowers `<Target as Interface>::Member`.
    ///
    /// A binder target must be bounded by the interface, so that the projection is
    /// supplied by the declaration's evidence rather than by an unchecked assumption.
    fn qualified_projection(
        &mut self,
        projection: compose_syntax::ast::ty::ProjectionType<'_>,
        generics: &BTreeSet<TypeParameterId>,
        self_ty: Option<&DeclaredType>,
    ) -> DeclaredType {
        let target = self.annotation_with_self(projection.target(), generics, self_ty);
        let interface_annotation = projection.interface();
        let interface = self.annotation_with_self(interface_annotation, generics, self_ty);
        let (identity, arguments) = match interface {
            DeclaredType::App(identity, arguments) if self.interface.is_interface(&identity) => {
                (identity, arguments)
            }
            DeclaredType::Unknown(cause) => return DeclaredType::Unknown(cause),
            _ => {
                return DeclaredType::Unknown(self.error(
                    interface_annotation.span(),
                    "qualified associated type requires an interface after `as`",
                ));
            }
        };
        let Some(name) = projection.try_member() else {
            return self.missing(&projection, "missing associated type name");
        };
        let Some(member) = self
            .declarations
            .associated()
            .member(&identity, name.as_str())
        else {
            return DeclaredType::Unknown(
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        name.span(),
                        format!("unknown associated type `{}`", name.as_str()),
                    )
                    .with_label(compose_syntax::Label::secondary(
                        interface_annotation.span(),
                        format!("this interface does not declare `{}`", name.as_str()),
                    )),
                ),
            );
        };
        if let DeclaredType::Param(parameter) = &target
            && !self
                .declarations
                .associated()
                .bounds(*parameter)
                .iter()
                .any(|bound| matches!(bound, DeclaredType::App(bounded, _) if *bounded == identity))
        {
            return DeclaredType::Unknown(
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        projection.target().span(),
                        "projection target is not bounded by this interface",
                    )
                    .with_label(compose_syntax::Label::secondary(
                        interface_annotation.span(),
                        "the declaration has no bound for this interface",
                    ))
                    .with_hint("add the interface as a bound of the type parameter"),
                ),
            );
        }
        if matches!(target, DeclaredType::Unknown(_)) {
            return target;
        }
        DeclaredType::Projection(Box::new(compose_typeinfo::semantic::Projection {
            target,
            interface: identity,
            arguments,
            member,
        }))
    }
}

impl Checker<'_, InterfaceCollector> {
    /// Collect a function signature before checking its body or call sites.
    fn collect(&mut self, item: FnItem<'_>) {
        // A body lost to a syntax error is already reported.
        if item.try_body().is_none() && !item.to_untyped().has_errors() {
            self.error(item.span(), "function declaration requires a body");
        }
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.function(name.span()) else {
            return;
        };
        let mut type_parameters = Vec::new();
        for ty in item.type_params().items() {
            if let Some(id) = self.type_parameter(ty.name().span()) {
                type_parameters.push(id);
            }
        }
        self.declarations.declare_binders(&type_parameters);
        let generics = type_parameters.iter().copied().collect();
        let mut bindings = Vec::new();
        let bounds = self.bounds_with_self(item.bounds(), &generics, None, Some(&mut bindings));
        let parameters = item
            .params()
            .children()
            .map(|param| {
                if param.name().is_none() {
                    let message = "only simple value parameters are supported";
                    let cause = if param.to_untyped().has_errors() {
                        self.syntax_cause(param.to_untyped(), message)
                    } else {
                        self.error(param.span(), message)
                    };
                    return compose_typeinfo::FunctionParameter::new(
                        None,
                        DeclaredType::Unknown(cause),
                    );
                }
                let name = param.name().map(|name| name.as_str().to_owned());
                let ty = match param.type_annotation() {
                    Some(ty) => self.annotation(ty, &generics),
                    None => self.missing(&param, "parameter requires a type annotation"),
                };
                match param.kind() {
                    ParamKind::Defaulted(_) => {
                        compose_typeinfo::FunctionParameter::optional(name.expect("named"), ty)
                    }
                    ParamKind::Pos(_) if param.is_variadic() => {
                        compose_typeinfo::FunctionParameter::variadic(name, ty)
                    }
                    ParamKind::Pos(_) => compose_typeinfo::FunctionParameter::new(name, ty),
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
        self.declarations.declare_function(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
                bounds,
                bindings,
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
        let parameters = self.declaration_parameters(class.type_params());
        self.declarations.declare_binders(&parameters);
        let identity = self.source_identity(symbol);
        let ty = DeclaredType::App(
            identity.clone(),
            parameters
                .iter()
                .copied()
                .map(DeclaredType::Param)
                .collect(),
        );
        self.declarations.declare_class(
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
            .declarations
            .class(symbol)
            .map(|class| class.parameters.clone())
        else {
            return;
        };
        let generics = parameters.iter().copied().collect();
        let fields = class
            .fields()
            .filter_map(|field| {
                // A field without a name declared no symbol; its error is already reported.
                let symbol = self.field(field.try_name()?.span())?;
                let ty = self.annotation(field.ty(), &generics);
                Some(SourceField {
                    name: field.name().as_str().to_owned(),
                    symbol,
                    ty,
                    public: field.is_public(),
                })
            })
            .collect();
        self.declarations.define_fields(symbol, fields);
    }

    fn collect_impl(&mut self, implementation: ImplBlock<'_>) {
        let Some(header) = self.implementation_header(implementation) else {
            return;
        };
        if header.interface.is_some() {
            self.collect_assignments(implementation, &header);
        }
        self.collect_implementation_methods(implementation, &header);
        if let Some(interface) = &header.interface {
            self.validate_interface_implementation(
                implementation,
                &header.parameters,
                &header.owner,
                interface,
            );
        }
    }

    fn collect_extension(&mut self, extension: ExtensionDecl<'_>) {
        let Some(provider) = extension
            .try_name()
            .and_then(|name| self.symbol(name.span()))
        else {
            return;
        };
        let parameter_sources = self.declaration_parameter_sources(extension.type_params());
        let parameters = self.declaration_parameters(extension.type_params());
        self.declarations.declare_binders(&parameters);
        let generics = parameters.iter().copied().collect();
        let header = ExtensionHeader {
            parameters,
            bounds: self.bounds(extension.bounds(), &generics),
            owner: self.annotation(extension.target(), &generics),
        };
        let constrained = constrained_declaration_parameters(
            std::iter::once(&header.owner),
            &header.bounds,
            &header.parameters,
        );
        for parameter in &header.parameters {
            if !constrained.contains(parameter)
                && let Some((parameter, span)) = parameter_sources.get(parameter)
            {
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        *span,
                        format!("type parameter `{parameter}` is unconstrained"),
                    )
                    .with_label_message("not connected to the extension target")
                    .with_label(compose_syntax::Label::secondary(
                        extension.target().span(),
                        format!("no predicate connects `{parameter}` to this target type"),
                    ))
                    .with_note(
                        "an extension parameter must appear in the target type or share a predicate with a parameter connected to it",
                    )
                    .with_hint(format!(
                        "use `{parameter}` in the extension target or connect it through a predicate"
                    ))
                    .with_hint(format!(
                        "otherwise remove `{parameter}` from the extension and declare it on the method that uses it"
                    )),
                );
            }
        }
        let mut names = BTreeSet::new();
        for method in extension.methods() {
            if method.try_body().is_none() {
                self.error(method.span(), "extension method requires a body");
            }
            if !names.insert(method.name().as_str().to_owned()) {
                self.error(method.name().span(), "duplicate extension member");
            }
            self.collect_method(
                method,
                &header.parameters,
                &header.owner,
                MemberRegistration::Extension(provider),
            );
            if let Some(symbol) = method
                .try_name()
                .and_then(|name| self.function(name.span()))
            {
                self.declarations
                    .extend_bounds(symbol, header.bounds.clone());
            }
        }
    }

    fn declaration_parameters(
        &self,
        parameters: Option<compose_syntax::ast::ty::TypeParams<'_>>,
    ) -> Vec<TypeParameterId> {
        parameters
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeParams::items)
            .filter_map(|parameter| self.type_parameter(parameter.name().span()))
            .collect()
    }

    fn declaration_parameter_sources(
        &self,
        parameters: Option<compose_syntax::ast::ty::TypeParams<'_>>,
    ) -> BTreeMap<TypeParameterId, (String, Span)> {
        parameters
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeParams::items)
            .filter_map(|parameter| {
                let name = parameter.name();
                self.type_parameter(name.span())
                    .map(|id| (id, (name.as_str().to_owned(), name.span())))
            })
            .collect()
    }

    fn implementation_header(
        &mut self,
        implementation: ImplBlock<'_>,
    ) -> Option<ImplementationHeader> {
        let parameter_sources = self.declaration_parameter_sources(implementation.type_params());
        let parameters = self.declaration_parameters(implementation.type_params());
        self.declarations.declare_binders(&parameters);
        let generics: BTreeSet<_> = parameters.iter().copied().collect();
        let bounds = self.bounds(implementation.bounds(), &generics);
        let owner_symbol = self.symbol(implementation.target().ident().span());
        let interface = implementation
            .interface()
            .map(|annotation| self.annotation(annotation, &generics));
        if interface.is_none() {
            let impl_module = self.source.resolution.module_at(implementation.span());
            let home = owner_symbol
                .and_then(|symbol| self.symbols().get(symbol))
                .map(|symbol| symbol.module_id);
            if impl_module
                .zip(home)
                .is_some_and(|(module, home)| module != home)
            {
                self.error(
                    implementation.span(),
                    "inherent implementation must be in the class's defining module",
                );
                return None;
            }
        }
        if interface.is_none()
            && owner_symbol.is_none_or(|symbol| self.declarations.class(symbol).is_none())
        {
            self.error(
                implementation.target().span(),
                "inherent impl target must be a class declared in this file",
            );
            return None;
        }
        let owner = self.annotation(implementation.target(), &generics);
        if self.header_has_projection(implementation, &owner, interface.as_ref()) {
            return None;
        }
        let interface = match interface {
            Some(DeclaredType::App(name, args)) if self.interface.contains(&name) => {
                Some(DeclaredType::App(name, args))
            }
            Some(_) => {
                self.error(implementation.span(), "impl requires an interface");
                return None;
            }
            None => None,
        };
        let constrained = constrained_declaration_parameters(
            std::iter::once(&owner).chain(interface.as_ref()),
            &bounds,
            &parameters,
        );
        let mut has_unconstrained_parameter = false;
        for parameter in &parameters {
            if !constrained.contains(parameter)
                && let Some((parameter, span)) = parameter_sources.get(parameter)
            {
                has_unconstrained_parameter = true;
                let mut diagnostic = SourceDiagnostic::error(
                    *span,
                    format!("type parameter `{parameter}` is unconstrained"),
                )
                .with_label_message("not connected to the implementation header")
                .with_label(compose_syntax::Label::secondary(
                    implementation.target().span(),
                    format!("no predicate connects `{parameter}` to this target type"),
                ))
                .with_note(
                    "an implementation parameter must connect to the target type or implemented interface",
                )
                .with_hint(format!(
                    "use `{parameter}` in a header type or connect it through a predicate"
                ))
                .with_hint(format!(
                    "otherwise remove `{parameter}` from the impl and declare it on the method that uses it"
                ));
                if let Some(interface) = implementation.interface() {
                    diagnostic = diagnostic.with_label(compose_syntax::Label::secondary(
                        interface.span(),
                        format!("`{parameter}` is not connected to this implemented interface"),
                    ));
                }
                self.add_diagnostic(diagnostic);
            }
        }
        if has_unconstrained_parameter {
            return None;
        }
        if let Some(interface) = &interface
            && !self.register_source_implementation(implementation, &owner, interface, &bounds)
        {
            return None;
        }
        Some(ImplementationHeader {
            parameters,
            bounds,
            owner,
            interface,
        })
    }

    fn register_source_implementation(
        &mut self,
        implementation: ImplBlock<'_>,
        owner: &DeclaredType,
        interface: &DeclaredType,
        bounds: &[crate::solver::DeclaredBound],
    ) -> bool {
        let DeclaredType::App(identity, arguments) = interface else {
            unreachable!("validated interface")
        };
        let owned_interface = self.interface.owns(identity);
        let locals: std::collections::HashSet<_> = self
            .declarations
            .classes()
            .map(|class| class.identity.clone())
            .chain(self.interface.owned_identities().cloned())
            .collect();
        let slots: Vec<_> = std::iter::once(owner).chain(arguments).collect();
        let first_local = slots
            .iter()
            .position(|ty| matches!(ty, DeclaredType::App(name, _) if locals.contains(name)));
        if !owned_interface
            && first_local
                .is_none_or(|index| slots[..index].iter().any(|ty| has_uncovered_parameter(ty)))
        {
            self.error(
                implementation.span(),
                "foreign interface impl requires an outer local nominal type in Self or an interface argument, with no uncovered parameters before it",
            );
            return false;
        }
        let candidate = compose_typeinfo::InterfaceImplementation {
            interface: interface.clone(),
            target: owner.clone(),
            bounds: bounds.to_vec(),
        };
        if self.interface.implementations().iter().any(|registered| {
            compose_typeinfo::coherence::implementations_overlap(registered, &candidate)
        }) {
            self.error(
                implementation.span(),
                "overlapping interface implementation",
            );
            return false;
        }
        self.interface.register(implementation.span(), candidate);
        true
    }

    /// Reports a projection in an implementation's target or interface.
    ///
    /// Implementation selection matches header types structurally; a projection would
    /// make selection depend on another implementation's assignment.
    fn header_has_projection(
        &mut self,
        implementation: ImplBlock<'_>,
        owner: &DeclaredType,
        interface: Option<&DeclaredType>,
    ) -> bool {
        let found = declared_type_has_projection(owner)
            || interface.is_some_and(declared_type_has_projection);
        if found {
            self.error(
                implementation.span(),
                "implementation headers cannot contain associated type projections",
            );
        }
        found
    }

    /// Reports assignments whose expansion reaches themselves again.
    ///
    /// Each reported assignment becomes recovery, so one diagnostic covers its cycle and
    /// later expansion through the other members of that cycle terminates.
    fn validate_assignment_cycles(&mut self, implementations: &[ImplBlock<'_>]) {
        for implementation in implementations {
            let Some(id) = self.interface.implementation_at(implementation.span()) else {
                continue;
            };
            let DeclaredType::App(identity, _) =
                &self.interface.implementation_templates()[id.index()].interface
            else {
                continue;
            };
            let identity = identity.clone();
            for assignment in implementation.associated_types() {
                let Some(name) = assignment.try_name() else {
                    continue;
                };
                let Some(member) = self
                    .declarations
                    .associated()
                    .member(&identity, name.as_str())
                else {
                    continue;
                };
                if associated::is_cyclic(id, member, &self.interface) {
                    let cause = self.add_diagnostic(
                        SourceDiagnostic::error(
                            assignment.ty().span(),
                            format!(
                                "associated type `{}` is defined in terms of itself",
                                name.as_str()
                            ),
                        )
                        .with_note("expanding this assignment through the selected implementations reaches it again"),
                    );
                    self.interface
                        .assign(id, member, DeclaredType::Unknown(cause));
                }
            }
        }
    }

    /// Replaces projections in collected signatures and fields once every implementation
    /// and assignment is known; projections from rigid binders remain symbolic.
    fn normalize_declared_projections(&mut self) {
        let interfaces = &self.interface;
        self.declarations
            .rewrite_types(|ty| associated::normalize(ty, interfaces));
    }

    /// Records an interface implementation's associated assignments.
    ///
    /// Reports assignments to undeclared or repeated members and members left unassigned.
    /// A missing or invalid assignment is recorded as recovery so later projections
    /// reuse its diagnostic instead of reporting the implementation again.
    fn collect_assignments(
        &mut self,
        implementation: ImplBlock<'_>,
        header: &ImplementationHeader,
    ) {
        let Some(DeclaredType::App(identity, _)) = &header.interface else {
            return;
        };
        let Some(id) = self.interface.implementation_at(implementation.span()) else {
            return;
        };
        let members = self.declarations.associated().members(identity).to_vec();
        let generics: BTreeSet<_> = header.parameters.iter().copied().collect();
        let mut assigned = BTreeMap::new();
        for assignment in implementation.associated_types() {
            let Some(name) = assignment.try_name() else {
                continue;
            };
            let Some(member) = members.iter().find(|member| member.name == name.as_str()) else {
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        name.span(),
                        format!(
                            "`{}` is not an associated type of the implemented interface",
                            name.as_str()
                        ),
                    )
                    .with_label(compose_syntax::Label::secondary(
                        implementation
                            .interface()
                            .map_or_else(|| implementation.span(), |interface| interface.span()),
                        "this interface does not declare it",
                    )),
                );
                continue;
            };
            if let Some(first) = assigned.get(&member.id) {
                self.add_diagnostic(
                    SourceDiagnostic::error(
                        name.span(),
                        format!(
                            "associated type `{}` is assigned more than once",
                            name.as_str()
                        ),
                    )
                    .with_label(compose_syntax::Label::secondary(
                        *first,
                        "first assigned here",
                    )),
                );
                continue;
            }
            assigned.insert(member.id, name.span());
            let ty = self.annotation_with_self(assignment.ty(), &generics, Some(&header.owner));
            self.interface.assign(id, member.id, ty);
        }
        let missing: Vec<_> = members
            .iter()
            .filter(|member| !assigned.contains_key(&member.id))
            .collect();
        if missing.is_empty() {
            return;
        }
        let names = missing
            .iter()
            .map(|member| format!("`{}`", member.name))
            .collect::<Vec<_>>()
            .join(", ");
        let cause = self.add_diagnostic(
            SourceDiagnostic::error(
                implementation.span(),
                format!("missing associated type {names} in interface implementation"),
            )
            .with_hint(
                "assign each associated type the interface declares, as in `type Item = Int;`",
            ),
        );
        for member in missing {
            self.interface
                .assign(id, member.id, DeclaredType::Unknown(cause));
        }
    }

    fn collect_implementation_methods(
        &mut self,
        implementation: ImplBlock<'_>,
        header: &ImplementationHeader,
    ) {
        // An inherent duplicate is reported when its member is collected; an interface
        // implementation keeps the first override of each name.
        let mut names = BTreeSet::new();
        for method in implementation.methods() {
            if method.try_body().is_none() {
                self.error(method.span(), "implementation method requires a body");
            }
            let duplicate = header.interface.is_some()
                && method
                    .try_name()
                    .is_some_and(|name| !names.insert(name.as_str().to_owned()));
            if duplicate {
                self.error(method.name().span(), "duplicate implementation member");
            }
            self.collect_method(
                method,
                &header.parameters,
                &header.owner,
                if header.interface.is_none() {
                    MemberRegistration::Inherent
                } else {
                    MemberRegistration::None
                },
            );
            if let Some(symbol) = method.try_name().and_then(|n| self.function(n.span())) {
                self.declarations
                    .extend_bounds(symbol, header.bounds.clone());
                if duplicate {
                    continue;
                }
                if let Some(index) = self.interface.implementation_at(implementation.span()) {
                    self.interface
                        .record_override(index, method.name().as_str().into(), symbol);
                }
            }
        }
    }

    fn validate_interface_implementation(
        &mut self,
        implementation: ImplBlock<'_>,
        impl_parameters: &[TypeParameterId],
        owner: &DeclaredType,
        interface: &DeclaredType,
    ) {
        let contracts: Vec<_> = self.declarations.members()
            .filter(|member| matches!((&member.owner, interface), (DeclaredType::App(a, _), DeclaredType::App(b, _)) if a == b))
            .map(|member| {
                (
                    member.name.clone(),
                    self.declarations.signature(member.symbol).expect("declared callable").clone(),
                    member.receiver,
                    self.interface.prototype(member.symbol).cloned(),
                )
            })
            .collect();
        for (name, contract, receiver, prototype) in contracts {
            let Some(method) = implementation
                .methods()
                .find(|method| method.name().as_str() == name)
            else {
                if prototype
                    .as_ref()
                    .and_then(SyntaxNode::cast::<FnItem<'_>>)
                    .is_none_or(|method| method.try_body().is_none())
                {
                    self.error(
                        implementation.span(),
                        format!("missing interface method `{name}`"),
                    );
                }
                continue;
            };
            self.validate_interface_override(
                method,
                &InterfaceOverride {
                    implementation_parameters: impl_parameters,
                    owner,
                    interface,
                    contract: &contract,
                    receiver,
                    prototype: prototype.as_ref(),
                },
            );
        }
        for method in implementation.methods() {
            let known = self.declarations.members().any(|member| {
                matches!((&member.owner, interface), (DeclaredType::App(a, _), DeclaredType::App(b, _)) if a == b)
                    && member.name == method.name().as_str()
            });
            if !known {
                self.error(method.span(), "method is not declared by this interface");
            }
        }
    }

    fn validate_interface_override(
        &mut self,
        method: FnItem<'_>,
        expected: &InterfaceOverride<'_>,
    ) {
        let Some(symbol) = self.function(method.name().span()) else {
            return;
        };
        let actual = self
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .clone();
        let mut substitutions = self.interface_substitutions(expected.owner, expected.interface);
        let method_parameters: Vec<_> = expected
            .contract
            .type_parameters
            .iter()
            .filter(|parameter| !substitutions.contains_key(parameter))
            .copied()
            .collect();
        let actual_parameters = &actual.type_parameters[expected.implementation_parameters.len()..];
        for (from, to) in method_parameters.iter().zip(actual_parameters) {
            substitutions.insert(*from, DeclaredType::Param(*to));
        }
        let expected_parameters: Vec<_> = expected
            .contract
            .parameters
            .iter()
            .enumerate()
            .map(|(index, parameter)| {
                parameter.map_type(
                    if index == 0 && expected.receiver != compose_typeinfo::Receiver::Associated {
                        expected.owner.clone()
                    } else {
                        substitute_declared_type(&parameter.ty, &substitutions)
                    },
                )
            })
            .collect();
        let contract_requirement_count = expected
            .prototype
            .and_then(SyntaxNode::cast::<FnItem<'_>>)
            .map_or(0, |method| {
                method
                    .bounds()
                    .iter()
                    .map(|bound| bound.requirements().count())
                    .sum()
            });
        let actual_requirement_count: usize = method
            .bounds()
            .iter()
            .map(|bound| bound.requirements().count())
            .sum();
        let expected_bounds: Vec<_> = expected
            .contract
            .bounds
            .iter()
            .take(contract_requirement_count)
            .map(|(target, interface, mode)| {
                (
                    substitute_declared_type(target, &substitutions),
                    substitute_declared_type(interface, &substitutions),
                    *mode,
                )
            })
            .collect();
        let actual_bounds = &actual.bounds[..actual_requirement_count];
        if expected_bounds.len() != actual_bounds.len()
            || expected_bounds
                .iter()
                .any(|bound| !actual_bounds.contains(bound))
        {
            self.error(method.span(), "override must preserve its interface requirement scheme; it cannot strengthen a dynamic bound to concrete");
        }
        // Projections such as `Self::Item` compare by the assignments of this implementation.
        let actual_type = associated::normalize(
            &DeclaredType::Fn(actual.parameters.clone(), Box::new(actual.result.clone())),
            &self.interface,
        );
        let expected_type = associated::normalize(
            &DeclaredType::Fn(
                expected_parameters,
                Box::new(substitute_declared_type(
                    &expected.contract.result,
                    &substitutions,
                )),
            ),
            &self.interface,
        );
        if actual_type != expected_type || actual_parameters.len() != method_parameters.len() {
            self.error(
                method.span(),
                "method does not match its interface signature",
            );
        }
    }

    fn interface_substitutions(
        &self,
        owner: &DeclaredType,
        interface: &DeclaredType,
    ) -> BTreeMap<TypeParameterId, DeclaredType> {
        let mut substitutions = BTreeMap::new();
        if let DeclaredType::App(identity, arguments) = interface
            && let Some(self_parameter) = self.interface.self_parameter(identity)
        {
            substitutions.insert(*self_parameter, owner.clone());
            let template = self
                .declarations
                .types()
                .values()
                .find(|ty| matches!(ty, DeclaredType::App(name, _) if name == identity))
                .expect("interface template");
            if let DeclaredType::App(_, parameters) = template {
                for (parameter, argument) in parameters.iter().zip(arguments) {
                    if let DeclaredType::Param(id) = parameter {
                        substitutions.insert(*id, argument.clone());
                    }
                }
            }
        }
        substitutions
    }

    fn collect_method(
        &mut self,
        item: FnItem<'_>,
        impl_parameters: &[TypeParameterId],
        owner: &DeclaredType,
        registration: MemberRegistration,
    ) {
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.function(name.span()) else {
            return;
        };
        let mut type_parameters = impl_parameters.to_vec();
        for ty in item.type_params().items() {
            if let Some(id) = self.type_parameter(ty.name().span()) {
                type_parameters.push(id);
            }
        }
        self.declarations
            .declare_binders(&type_parameters[impl_parameters.len()..]);
        let generics = type_parameters.iter().copied().collect();
        // Bounds come first: shorthand projections in the signature select through them.
        let mut bindings = Vec::new();
        let bounds =
            self.bounds_with_self(item.bounds(), &generics, Some(owner), Some(&mut bindings));
        let (parameters, receiver) = self.collect_method_parameters(item, owner, &generics);
        let result = match item.return_type() {
            Some(ty) => self.annotation_with_self(ty, &generics, Some(owner)),
            None => DeclaredType::Unit,
        };
        let public = item.is_public()
            || matches!(owner, DeclaredType::App(identity, _) if self.interface.contains(identity));
        let duplicate = matches!(registration, MemberRegistration::Inherent)
            && self
                .declarations
                .members()
                .any(|member| member.owner == *owner && member.name == name.as_str());
        if duplicate {
            self.error(name.span(), "duplicate inherent member");
        }
        let member =
            (!matches!(registration, MemberRegistration::None) && !duplicate).then(|| Member {
                owner: owner.clone(),
                name: name.as_str().to_owned(),
                symbol,
                receiver,
                extension: match registration {
                    MemberRegistration::Extension(provider) => Some(provider),
                    MemberRegistration::None | MemberRegistration::Inherent => None,
                },
            });
        self.declarations.declare_method(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
                bounds,
                bindings,
            },
            owner.clone(),
            public,
            member,
        );
    }

    /// Lowers one method's authored parameters and determines its receiver mode.
    fn collect_method_parameters(
        &mut self,
        item: FnItem<'_>,
        owner: &DeclaredType,
        generics: &BTreeSet<TypeParameterId>,
    ) -> (
        Vec<compose_typeinfo::FunctionParameter<DeclaredType>>,
        compose_typeinfo::Receiver,
    ) {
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
                if param.name().is_none() {
                    return compose_typeinfo::FunctionParameter::new(
                        None,
                        DeclaredType::Unknown(self.error(
                            param.span(),
                            "only positional value parameters are supported",
                        )),
                    );
                }
                let ty = match param.type_annotation() {
                    Some(ty) => self.annotation_with_self(ty, generics, Some(owner)),
                    None => self.missing(&param, "parameter requires a type annotation"),
                };
                let name = param.name().map(|name| name.as_str().to_owned());
                match param.kind() {
                    ParamKind::Defaulted(_) => {
                        compose_typeinfo::FunctionParameter::optional(name.expect("named"), ty)
                    }
                    ParamKind::Pos(_) if param.is_variadic() => {
                        compose_typeinfo::FunctionParameter::variadic(name, ty)
                    }
                    ParamKind::Pos(_) => compose_typeinfo::FunctionParameter::new(name, ty),
                }
            })
            .collect::<Vec<_>>();
        if let Err(message) = compose_typeinfo::semantic::validate_parameters(&parameters) {
            self.error(item.params().span(), message);
        }
        (parameters, receiver)
    }
}

impl Checker<'_> {
    /// Assemble the independently collected checker outputs into file analysis.
    ///
    /// Frontend, declaration, and body diagnostics are merged by identity;
    /// member selections are translated into interface dispatch entries; and
    /// advisory diagnostics are filtered only after semantic checking finishes.
    fn finish(
        self,
        bodies: BTreeMap<ExprId, TypingResult>,
        declaration_diagnostics: &[TypeDiagnostic],
        policy: &compose_library::diag::DiagnosticPolicy,
    ) -> FileAnalysis {
        let diagnostics = self
            .diagnostics
            .finish(&bodies, declaration_diagnostics, policy);
        let expressions = self
            .expressions
            .finish(&self.declarations, &self.interface, bodies);
        let declarations = self.declarations.finish();
        FileAnalysis {
            declarations: FileDeclarations::new(declarations, self.interface),
            expressions,
            diagnostics,
        }
    }
}

/// Source declarations grouped for ordered registration and later body checking.
struct SourceDeclarations<'a> {
    functions: Vec<FnItem<'a>>,
    interfaces: Vec<InterfaceDecl<'a>>,
    implementations: Vec<ImplBlock<'a>>,
    extensions: Vec<ExtensionDecl<'a>>,
    classes: Vec<ClassDecl<'a>>,
}

impl<'a> SourceDeclarations<'a> {
    /// Discover declarations across every source without descending into owned members.
    fn collect(sources: &'a [compose_syntax::Source]) -> Self {
        let mut declarations = Self {
            functions: Vec::new(),
            interfaces: Vec::new(),
            implementations: Vec::new(),
            extensions: Vec::new(),
            classes: Vec::new(),
        };
        for source in sources {
            let root = source.root_node();
            collect_functions(root, &mut declarations.functions);
            collect_interfaces(root, &mut declarations.interfaces);
            collect_implementations(root, &mut declarations.implementations);
            collect_extensions(root, &mut declarations.extensions);
            collect_classes(root, &mut declarations.classes);
        }
        declarations
    }

    /// Register declaration shapes in dependency order before any body is checked.
    fn register(&self, checker: &mut Checker<'_, InterfaceCollector>) {
        for interface in &self.interfaces {
            checker.declare_interface(*interface);
        }
        for class in &self.classes {
            checker.declare_class(*class);
        }
        for class in &self.classes {
            checker.define_class(*class);
        }
        for interface in &self.interfaces {
            checker.define_interface(*interface);
        }
        for function in &self.functions {
            checker.collect(*function);
        }
        for implementation in &self.implementations {
            checker.collect_impl(*implementation);
        }
        for extension in &self.extensions {
            checker.collect_extension(*extension);
        }
        checker.validate_assignment_cycles(&self.implementations);
        checker.normalize_declared_projections();
    }
}

/// Collect free functions, leaving interface and implementation members to their owners.
fn collect_functions<'a>(node: &'a SyntaxNode, out: &mut Vec<FnItem<'a>>) {
    if node.cast::<ImplBlock<'_>>().is_some()
        || node.cast::<InterfaceDecl<'_>>().is_some()
        || node.cast::<ExtensionDecl<'_>>().is_some()
    {
        return;
    }
    if let Some(item) = node.cast() {
        out.push(item);
    }
    for child in node.children() {
        collect_functions(child, out);
    }
}

/// Collect each extension once without descending into its methods.
fn collect_extensions<'a>(node: &'a SyntaxNode, out: &mut Vec<ExtensionDecl<'a>>) {
    if let Some(extension) = node.cast() {
        out.push(extension);
        return;
    }
    for child in node.children() {
        collect_extensions(child, out);
    }
}

/// Collect each implementation once without descending into its methods.
fn collect_implementations<'a>(node: &'a SyntaxNode, out: &mut Vec<ImplBlock<'a>>) {
    if let Some(implementation) = node.cast() {
        out.push(implementation);
        return;
    }
    for child in node.children() {
        collect_implementations(child, out);
    }
}

/// Collect class declarations, including declarations nested in source items.
fn collect_classes<'a>(node: &'a SyntaxNode, out: &mut Vec<ClassDecl<'a>>) {
    if let Some(class) = node.cast() {
        out.push(class);
    }
    for child in node.children() {
        collect_classes(child, out);
    }
}

/// Collect each interface once without descending into its methods.
fn collect_interfaces<'a>(node: &'a SyntaxNode, out: &mut Vec<InterfaceDecl<'a>>) {
    if let Some(interface) = node.cast() {
        out.push(interface);
        return;
    }
    for child in node.children() {
        collect_interfaces(child, out);
    }
}

/// Root source and the deduplicated source set participating in one check.
struct CheckInput {
    root: compose_syntax::Source,
    sources: Vec<compose_syntax::Source>,
}

impl CheckInput {
    /// Load a standalone entry source or reuse the sources already owned by a module graph.
    fn load(world: &dyn World, graph: Option<&compose_project::ModuleGraph>) -> FileResult<Self> {
        let root = match graph {
            Some(graph) => graph.root().source.clone(),
            None => world.source(world.entry_point())?,
        };
        let sources = match graph {
            Some(graph) => {
                let mut seen = BTreeSet::new();
                graph
                    .modules()
                    .map(|(_, module)| module)
                    .filter(|module| seen.insert(module.source.id()))
                    .map(|module| module.source.clone())
                    .collect()
            }
            None => vec![root.clone()],
        };
        Ok(Self { root, sources })
    }

    /// Assign stable expression identities across all participating sources.
    fn expression_ids(&self) -> ExprIdTable {
        let mut ids = ExprIdTable::new();
        for source in &self.sources {
            ids.visit_node(source.root_node());
        }
        ids
    }

    /// Gather parser warnings from every source participating in the check.
    fn warnings(&self) -> Vec<SourceDiagnostic> {
        self.sources
            .iter()
            .flat_map(compose_syntax::Source::warnings)
            .map(Into::into)
            .collect()
    }
}

/// Attach syntax and resolution failures to the expressions they invalidate.
///
/// The checker keeps all frontend failures in one identity-indexed store. Root
/// causes are also associated with expression IDs so later body checking can
/// suppress diagnostics that merely cascade from an earlier failure. Validation
/// diagnostics are recorded too, but never as root causes.
fn register_frontend_diagnostics(
    checker: &mut Checker<'_, InterfaceCollector>,
    input: &CheckInput,
    ids: &ExprIdTable,
    resolution: &ResolutionResult,
    linked_program: bool,
) {
    for error in input
        .sources
        .iter()
        .flat_map(|source| source.root_node().errors())
    {
        let span = error.span;
        let cause = checker.diagnostics.record(error.into());
        if let Some(id) = ids.get_expr_id(span) {
            checker.diagnostics.associate_root(id, cause);
        }
    }
    // A liberal shape is analysed under its obvious reading, so its diagnostic is
    // never the root cause of an unknown.
    for diagnostic in input
        .sources
        .iter()
        .flat_map(|source| compose_syntax::validate(source.root_node()))
    {
        checker.diagnostics.record(diagnostic.into());
    }

    if !linked_program {
        reject_unlinked_items(input.root.root_node(), checker);
    }

    for error in resolution.sink().errors() {
        let cause = checker.diagnostics.record(error.clone());
        if let Some(id) = ids.get_expr_id(error.span) {
            checker.diagnostics.associate_root(id, cause);
        }
    }
    for unresolved in resolution.unresolved_symbols() {
        if let Some(span) = ids.get_span(unresolved.expr_id) {
            let cause = checker.error(span, format!("unresolved symbol `{}`", unresolved.name));
            checker
                .diagnostics
                .associate_root(unresolved.expr_id, cause);
        }
    }
}

/// Reject project-only syntax when checking an isolated source file.
fn reject_unlinked_items(node: &SyntaxNode, checker: &mut Checker<'_, InterfaceCollector>) {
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

/// Verify that source implementations do not occupy pairs reserved for forwarding.
///
/// Coherence operates on portable templates. A conflict is reported at the last
/// implementation because the current coherence result does not retain the
/// particular source declaration that completed the conflicting graph.
fn validate_reserved_implementations(
    checker: &mut Checker<'_>,
    declarations: &SourceDeclarations<'_>,
    fallback_span: Span,
) {
    let interface_templates: Vec<_> = checker
        .declarations
        .types()
        .values()
        .filter(|ty| {
            matches!(
                ty,
                DeclaredType::App(identity, _) if checker.interface.contains(identity)
            )
        })
        .cloned()
        .collect();
    for conflict in compose_typeinfo::coherence::reserved_conflicts(
        interface_templates,
        checker.interface.implementations(),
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
            declarations
                .implementations
                .last()
                .map_or(fallback_span, AstNode::span),
            message,
        );
    }
}

/// Enforce the executable contract on the root module's `main` declaration.
fn validate_entrypoint(checker: &mut Checker<'_>, graph: &compose_project::ModuleGraph) {
    let mains: Vec<_> = graph
        .root()
        .body_node()
        .children()
        .filter_map(SyntaxNode::cast::<FnItem<'_>>)
        .filter(|item| item.try_name().is_some_and(|name| name.as_str() == "main"))
        .collect();
    if mains.len() != 1 {
        checker.error(
            graph.root().body,
            "executable requires exactly one root-level `fn main`",
        );
        return;
    }

    let main = mains[0];
    if main.type_params().items().next().is_some() {
        checker.error(main.span(), "`main` must not be generic");
    }
    if main.params().children().next().is_some() {
        checker.error(main.params().span(), "`main` must have no parameters");
    }
    if let Some(signature) = main
        .try_name()
        .and_then(|name| checker.function(name.span()))
        .and_then(|symbol| checker.declarations.signature(symbol))
        && !matches!(
            signature.result,
            DeclaredType::Unit | DeclaredType::Never | DeclaredType::Unknown(_)
        )
    {
        checker.error(main.span(), "`main` must return `()` or `!`");
    }
}

/// Lower every declared type once so invalid unused declarations still fail.
///
/// Each signature, field, and implementation is checked in a fresh solver. Its
/// declared bounds seed that solver before the contained types are lowered.
fn validate_declarations(
    checker: &mut Checker<'_>,
    ids: &ExprIdTable,
    resolution: &ResolutionResult,
) -> Vec<TypeDiagnostic> {
    use crate::declared::LowerDeclared;

    let declaration_sets: Vec<_> = checker
        .declarations
        .signatures()
        .filter_map(|(symbol, signature)| {
            let span = resolution
                .symbol_table()
                .get(symbol)?
                .metadata()
                .symbol_origin
                .expr_id()
                .and_then(|id| ids.get_span(id))?;
            let types = signature
                .parameters
                .iter()
                .map(|parameter| parameter.ty.clone())
                .chain(std::iter::once(signature.result.clone()))
                .collect::<Vec<_>>();
            Some((span, types, signature.bounds.clone(), true))
        })
        .chain(
            checker
                .declarations
                .classes()
                .flat_map(|class| class.fields.iter())
                .filter_map(|field| {
                    let span = resolution
                        .symbol_table()
                        .get(field.symbol)?
                        .metadata()
                        .symbol_origin
                        .expr_id()
                        .and_then(|id| ids.get_span(id))?;
                    Some((span, vec![field.ty.clone()], vec![], true))
                }),
        )
        .chain(
            checker
                .interface
                .implementation_sources()
                .iter()
                .map(|(span, index)| {
                    let implementation = &checker.interface.implementations()[index.index()];
                    (
                        *span,
                        vec![
                            implementation.target.clone(),
                            implementation.interface.clone(),
                        ],
                        implementation.bounds.clone(),
                        false,
                    )
                }),
        )
        .collect();

    let mut diagnostics = Vec::new();
    for (span, types, bounds, existential_uses) in declaration_sets {
        let mut solver = checker.new_solver();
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
        diagnostics.extend(solver.finish().diagnostics().iter().cloned());
    }
    diagnostics
}

/// Check module bodies first, then every declared callable body.
fn check_bodies(
    checker: &mut Checker<'_>,
    input: &CheckInput,
    declarations: &SourceDeclarations<'_>,
    graph: Option<&compose_project::ModuleGraph>,
) -> BTreeMap<ExprId, TypingResult> {
    let mut bodies = BTreeMap::new();
    if let Some(graph) = graph {
        for (_, module) in graph.modules() {
            crate::body::check_module(checker, module.body_node(), &mut bodies);
        }
    } else {
        crate::body::check_module(checker, input.root.root_node(), &mut bodies);
    }
    for item in &declarations.functions {
        crate::body::check_function(checker, *item, &mut bodies);
    }
    for interface in &declarations.interfaces {
        for method in interface.methods() {
            crate::body::check_function(checker, method, &mut bodies);
        }
    }
    for implementation in &declarations.implementations {
        for method in implementation.methods() {
            crate::body::check_function(checker, method, &mut bodies);
        }
    }
    for extension in &declarations.extensions {
        for method in extension.methods() {
            crate::body::check_function(checker, method, &mut bodies);
        }
    }
    bodies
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
///
/// # Errors
///
/// Returns a file-loading error from the world when a participating source is unavailable.
pub fn check_program(
    world: &dyn World,
    graph: &compose_project::ModuleGraph,
) -> FileResult<FileCheckResult> {
    check_sources(world, Some(graph))
}

/// Run the file checker as an ordered pipeline over shared source identities.
///
/// This function deliberately stays at phase level: load and index sources,
/// resolve names, register declarations, validate global contracts, check
/// bodies, and finally assemble the public report.
fn check_sources(
    world: &dyn World,
    graph: Option<&compose_project::ModuleGraph>,
) -> FileResult<FileCheckResult> {
    let input = CheckInput::load(world, graph)?;
    let source = &input.root;
    let sources = &input.sources;
    let ids = input.expression_ids();
    let mut resolver = NameResolver::new(&ids, world);

    let library = register_library_declarations(&mut resolver, &world.library().type_info);
    let resolution = match graph {
        Some(graph) => resolver.resolve_program(graph),
        None => resolver.resolve(),
    };
    let mut checker = Checker::new(&ids, &resolution, &library, input.warnings());
    register_frontend_diagnostics(&mut checker, &input, &ids, &resolution, graph.is_some());

    let declarations = SourceDeclarations::collect(sources);
    declarations.register(&mut checker);
    let mut checker = checker.finish_declarations();
    validate_reserved_implementations(&mut checker, &declarations, source.root_node().span());

    if let Some(graph) = graph {
        validate_entrypoint(&mut checker, graph);
    }

    let declaration_diagnostics = validate_declarations(&mut checker, &ids, &resolution);
    let bodies = check_bodies(&mut checker, &input, &declarations, graph);
    let policy = world.diagnostic_policy();
    let analysis = checker.finish(bodies, &declaration_diagnostics, &policy);
    Ok(FileCheckResult::new(
        FileSource::new(ids, resolution),
        analysis.declarations,
        analysis.expressions,
        analysis.diagnostics,
    ))
}
