//! File orchestration, declaration collection and diagnostic ownership.
use crate::storage::IdStore;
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
use compose_typeinfo::{FieldId, FieldSlot, FunctionId, ImplementationId, TypeParameterId};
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

/// Source identities and name-resolution output shared by every later phase.
pub struct FileSource {
    /// Real syntax identities shared by resolution and all body tables.
    pub expression_ids: ExprIdTable,
    /// Resolved names and scopes used during lowering.
    pub resolution: ResolutionResult,
}

/// Portable declarations collected independently of executable bodies.
pub struct FileDeclarations {
    /// Source overrides used for documentation after selecting an implementation.
    pub implementation_members: BTreeMap<(ImplementationId, String), FunctionId>,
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
    pub implementation_sources: BTreeMap<Span, ImplementationId>,
    /// Signatures are independent of their bodies and of all call sites.
    pub signatures: BTreeMap<FunctionId, DeclaredSignature>,
    /// Declared source field types keyed by their member identity.
    pub member_types: BTreeMap<FieldId, DeclaredType>,
    /// Source class storage layouts; each layout fixes its field order.
    pub class_layouts: Vec<ClassLayout>,
}

/// Per-expression results produced while checking module and function bodies.
pub struct FileExpressions {
    /// Interface contracts selected for member dispatch, keyed by source use.
    pub interface_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    /// Resolved member uses, including fields, paths, and method calls.
    pub members: BTreeMap<ExprId, SymbolId>,
    /// Module and function bodies keyed by their actual syntax identity.
    pub bodies: BTreeMap<ExprId, TypingResult>,
}

/// Errors, warnings, and source context retained for diagnostic presentation.
pub struct FileDiagnostics {
    ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
    /// File-wide lookup for every cause, including imported declaration errors.
    pub errors: BTreeMap<DiagnosticId, CheckDiagnostic>,
    /// Non-fatal parser warnings, kept separate from errors.
    pub warnings: Vec<SourceDiagnostic>,
}

/// Checker-owned output that does not retain the borrowed source index.
struct FileAnalysis {
    declarations: FileDeclarations,
    expressions: FileExpressions,
    diagnostics: FileDiagnostics,
}

/// Partial semantic output remains available even when the file has errors.
pub struct FileCheckResult {
    /// Source identities and resolution shared by downstream adapters.
    pub source: FileSource,
    /// Portable declaration information.
    pub declarations: FileDeclarations,
    /// Results of checking executable expressions.
    pub expressions: FileExpressions,
    /// Structured errors and warnings.
    pub messages: FileDiagnostics,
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

impl FileCheckResult {
    /// Join a callable declaration's metadata and signature, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    #[must_use]
    pub fn function(&self, id: FunctionId) -> Option<FunctionInfo<'_>> {
        let symbols = &self.source.resolution.symbol_table;
        symbols.get(id)?;
        let canonical = FunctionId::from_symbol(symbols.canonical(id.symbol()));
        Some(FunctionInfo {
            symbol: symbols.get(canonical)?,
            signature: self.declarations.signatures.get(&canonical)?,
        })
    }

    /// Join a field declaration's metadata and type, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    #[must_use]
    pub fn field(&self, id: FieldId) -> Option<FieldInfo<'_>> {
        let symbols = &self.source.resolution.symbol_table;
        symbols.get(id)?;
        let canonical = FieldId::from_symbol(symbols.canonical(id.symbol()));
        Some(FieldInfo {
            symbol: symbols.get(canonical)?,
            ty: self.declarations.member_types.get(&canonical)?,
        })
    }

    /// Returns the owning class layout and slot for a field declaration.
    ///
    /// Aliases are followed before matching. Missing or inconsistent entries
    /// in a partial report return `None`.
    #[must_use]
    pub fn field_layout(&self, id: FieldId) -> Option<(&ClassLayout, &ClassFieldLayout)> {
        let symbols = &self.source.resolution.symbol_table;
        symbols.get(id)?;
        let canonical = FieldId::from_symbol(symbols.canonical(id.symbol()));
        self.declarations.class_layouts.iter().find_map(|class| {
            class
                .fields
                .iter()
                .find(|field| field.id == canonical)
                .map(|field| (class, field))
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
        let Some(expression) = self.source.expression_ids.get_expr_id(span) else {
            return vec![];
        };
        let origin = Origin::new(expression, span, OriginKind::Annotation);
        let mut solver = crate::TypeResolver::new();
        let interfaces = self
            .declarations
            .interface_self
            .keys()
            .cloned()
            .chain(self.declarations.prelude_interfaces.iter().cloned())
            .collect();
        solver.set_interfaces(interfaces, self.declarations.implementations.clone());
        for (subject, interface, mode) in bounds {
            let subject = subject.lower(&mut solver, &origin, &BTreeMap::new());
            let interface = interface.lower(&mut solver, &origin, &BTreeMap::new());
            solver.assume_bound(subject, interface, *mode);
        }
        let receiver = receiver
            .map_leaves(&mut crate::declared::unreachable_leaf, &mut |unknown| {
                unknown.clone()
            });
        let mut members: Vec<_> = self
            .declarations
            .declared_members
            .iter()
            .filter(|member| self.member_applies(member, &receiver, bounds, span, &solver))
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
        solver: &crate::TypeResolver,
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
                    Self::has_full_interface_evidence(receiver, identity, bounds);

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
        self.declarations.interface_self.contains_key(identity)
            || self.declarations.prelude_interfaces.contains(identity)
    }

    fn has_full_interface_evidence(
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
    #[must_use]
    pub fn is_concrete_member(&self, member: &Member) -> bool {
        let DeclaredType::App(identity, _) = &member.owner else {
            return false;
        };
        self.declarations.signatures[&member.symbol]
            .bounds
            .iter()
            .any(|(_, interface, mode)| {
                *mode == compose_typeinfo::EvidenceMode::Concrete
                    && matches!(interface,DeclaredType::App(name,_) if name == identity)
            })
    }
    /// Whether an interface declaration participates in lexical method lookup.
    #[must_use]
    pub fn interface_visible(&self, identity: &compose_typeinfo::TypeName, span: Span) -> bool {
        interface_visible(
            &self.source.resolution,
            &self.source.expression_ids,
            &self.declarations.type_templates,
            &self.declarations.prelude_interfaces,
            identity,
            span,
        )
    }
    /// Whether all checked declarations and bodies are valid.
    #[must_use]
    pub fn is_valid(&self) -> bool {
        self.messages.errors.is_empty()
    }

    /// Deterministic presentation order, independent of body scheduling.
    #[must_use]
    pub fn source_diagnostics(&self) -> Vec<SourceDiagnostic> {
        let mut diagnostics: Vec<_> = self
            .messages
            .errors
            .values()
            .map(|diagnostic| match diagnostic {
                CheckDiagnostic::Frontend(d) => d.clone(),
                CheckDiagnostic::Typing(d) => {
                    let mut diagnostic =
                        d.to_source_diagnostic_with_symbols(&self.source.resolution.symbol_table);
                    if let crate::DiagnosticPayload::MissingImplementation {
                        actual: actual @ crate::Type::Param(_),
                        interface,
                        concrete: true,
                        failure: compose_typeinfo::EvidenceFailure::Missing,
                    } = &d.payload
                    {
                        let subject = actual.map_leaves(
                            &mut crate::declared::unreachable_leaf,
                            &mut |_| d.id,
                        );
                        let required = interface.map_leaves(
                            &mut crate::declared::unreachable_leaf,
                            &mut |_| d.id,
                        );
                        if let Some((_, _, span)) = self
                            .messages
                            .ordinary_bound_sites
                            .iter()
                            .find(|(ty, bound, _)| *ty == subject && *bound == required)
                        {
                            let symbols = Some(&self.source.resolution.symbol_table);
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

/// Portable declarations accumulated before executable bodies are checked.
pub(crate) struct DeclarationState {
    /// Annotation templates keyed by resolved type symbols.
    pub(crate) types: BTreeMap<SymbolId, DeclaredType>,
    /// Source class declarations retained until layouts and bodies are checked.
    pub(crate) classes: BTreeMap<SymbolId, SourceClass>,
    /// Members available for receiver lookup and interface validation.
    pub(crate) members: Vec<Member>,
    /// Library identity used by temporary vector literal and iteration rules.
    pub(crate) vector: Option<compose_typeinfo::TypeName>,
    /// Signatures collected independently of executable bodies.
    pub(crate) signatures: BTreeMap<FunctionId, DeclaredSignature>,
    /// Portable declared type of each source field.
    pub(crate) member_types: BTreeMap<FieldId, DeclaredType>,
    /// Declared receiver type for each source method.
    pub(crate) method_owners: BTreeMap<FunctionId, DeclaredType>,
    /// Effective visibility of fields and methods after owner visibility is applied.
    pub(crate) member_public: BTreeMap<SymbolId, bool>,
}

/// Interface declarations, implementations, and dispatch facts for one file.
pub(crate) struct InterfaceState {
    /// Ordinary bounds that may explain a later concrete-evidence failure.
    pub(crate) ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
    /// Source member selected for each implementation slot and authored name.
    pub(crate) implementation_members: BTreeMap<(ImplementationId, String), FunctionId>,
    /// Dynamic/concrete surface requirements declared by each interface.
    pub(crate) requirements:
        std::collections::HashMap<compose_typeinfo::TypeName, crate::solver::InterfaceRequirement>,
    /// Interface selected while checking each overloaded operator expression.
    pub(crate) operator_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    /// Stable implementation identity assigned to each source declaration.
    pub(crate) implementation_sources: BTreeMap<Span, ImplementationId>,
    /// Interface method syntax retained for validating implementation overrides.
    pub(crate) prototypes: BTreeMap<FunctionId, SyntaxNode>,
    /// Methods declared directly by each source interface.
    pub(crate) methods: std::collections::HashMap<compose_typeinfo::TypeName, Vec<FunctionId>>,
    /// All interfaces visible to body solvers, including library interfaces.
    pub(crate) identities: std::collections::HashSet<compose_typeinfo::TypeName>,
    /// Library interfaces retained separately for implicit prelude visibility.
    pub(crate) library_identities: std::collections::HashSet<compose_typeinfo::TypeName>,
    /// Synthetic `Self` binder belonging to each declared interface.
    pub(crate) self_parameters:
        std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId>,
    /// Coherent implementation templates accumulated from library and source.
    pub(crate) implementations: Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>>,
}

/// Per-expression selections accumulated across checked bodies.
#[derive(Default)]
pub(crate) struct ExpressionState {
    /// Resolved member selected for each checked source expression.
    pub(crate) members: BTreeMap<ExprId, SymbolId>,
}

/// File-owned errors, root causes, and non-fatal warnings.
pub(crate) struct DiagnosticState {
    /// Frontend diagnostics addressable by body-local recovery types.
    pub(crate) errors: IdStore<DiagnosticId, SourceDiagnostic>,
    /// Previously reported frontend failures keyed by their originating syntax.
    pub(crate) roots: BTreeMap<ExprId, DiagnosticId>,
    /// Non-fatal diagnostics retained for the final file report.
    pub(crate) warnings: Vec<SourceDiagnostic>,
}

struct ImplementationHeader {
    parameters: Vec<TypeParameterId>,
    bounds: Vec<crate::solver::DeclaredBound>,
    owner: DeclaredType,
    interface: Option<DeclaredType>,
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
        _ => ty.clone(),
    }
}

/// Convert a phase-independent library type into a checker declaration type.
fn import_library_type(ty: &compose_typeinfo::semantic::DeclaredType) -> DeclaredType {
    ty.map_leaves(
        &mut crate::declared::unreachable_leaf,
        &mut crate::declared::unreachable_leaf,
    )
}

/// Convert a library callable while preserving its parameter and bound identities.
fn import_library_signature(signature: &compose_typeinfo::CallableSignature) -> DeclaredSignature {
    DeclaredSignature {
        type_parameters: signature
            .type_parameters
            .iter()
            .map(|parameter| parameter.id)
            .collect(),
        parameters: signature
            .parameters
            .iter()
            .map(|parameter| parameter.map_type(import_library_type(&parameter.ty)))
            .collect(),
        result: import_library_type(&signature.result),
        bounds: signature
            .bounds
            .iter()
            .map(|(ty, interface, mode)| {
                (
                    import_library_type(ty),
                    import_library_type(interface),
                    *mode,
                )
            })
            .collect(),
    }
}

/// Register library symbols with the resolver and retain their portable declarations.
///
/// Native type parameters are registered before name resolution so source and
/// library declarations share one symbol table. Language primitive aliases are
/// added here as the minimal environment that survives an empty library.
fn register_library_declarations(
    resolver: &mut NameResolver<'_, '_>,
    registry: &compose_typeinfo::TypeInfoRegistry,
) -> LibraryDeclarations {
    let mut types = BTreeMap::new();
    let mut signatures = BTreeMap::new();
    let mut members = Vec::new();
    let mut interface_self = std::collections::HashMap::new();

    for (name, registered) in registry.types() {
        let symbol = resolver.register_builtin(name, SymbolKind::Type);
        types.insert(symbol, import_library_type(registered.ty()));
        for method in &registered.definition().methods {
            for (subject, interface, _) in &method.signature.bounds {
                if let (
                    compose_typeinfo::TypeExpr::Param(parameter),
                    compose_typeinfo::TypeExpr::App(identity, _),
                ) = (subject, interface)
                    && identity == &registered.definition().identity
                {
                    interface_self.insert(identity.clone(), *parameter);
                }
            }
            for parameter in &method.signature.type_parameters {
                resolver.register_native_parameter(parameter.id, &parameter.name);
            }
            let symbol = resolver.register_builtin_member(&format!("{name}::{}", method.name));
            signatures.insert(symbol, import_library_signature(&method.signature));
            members.push(Member {
                owner: import_library_type(registered.ty()),
                name: method.name.clone(),
                symbol,
                receiver: method.receiver,
            });
        }
    }

    for (name, signature) in registry.functions() {
        for parameter in &signature.type_parameters {
            resolver.register_native_parameter(parameter.id, &parameter.name);
        }
        let symbol = resolver.register_builtin_function(name);
        signatures.insert(symbol, import_library_signature(signature));
    }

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

    let interfaces = registry
        .types()
        .filter(|(_, registered)| {
            matches!(
                registered.definition().kind,
                compose_typeinfo::DefinitionKind::Interface
            )
        })
        .map(|(_, registered)| registered.definition().identity.clone())
        .collect();
    let implementations = registry
        .implementations()
        .iter()
        .map(|implementation| compose_typeinfo::InterfaceImplementation {
            interface: import_library_type(&implementation.interface),
            target: import_library_type(&implementation.target),
            bounds: implementation
                .bounds
                .iter()
                .map(|(target, interface, mode)| {
                    (
                        import_library_type(target),
                        import_library_type(interface),
                        *mode,
                    )
                })
                .collect(),
        })
        .collect();

    LibraryDeclarations {
        types,
        signatures,
        members,
        interface_self,
        interfaces,
        implementations,
        vector: registry.vector().cloned(),
    }
}

/// Shared immutable resolution and portable declarations, plus file-owned errors.
/// Every body creates its own solver; no inference state is shared through this.
pub(crate) struct Checker<'a> {
    /// Syntax identities and resolved names shared by later checking stages.
    pub(crate) source: CheckerSource<'a>,
    /// Portable declarations collected before checking executable bodies.
    pub(crate) declarations: DeclarationState,
    /// Interface environment and evidence templates visible to body solvers.
    pub(crate) interface: InterfaceState,
    /// Expression selections accumulated while checking bodies.
    pub(crate) expressions: ExpressionState,
    /// File-owned diagnostics and their recovery identities.
    pub(crate) diagnostics: DiagnosticState,
}

impl Checker<'_> {
    /// Start source checking from resolved names and imported library declarations.
    fn new<'a>(
        ids: &'a ExprIdTable,
        resolution: &'a ResolutionResult,
        library: LibraryDeclarations,
        warnings: Vec<SourceDiagnostic>,
    ) -> Checker<'a> {
        Checker {
            source: CheckerSource { ids, resolution },
            declarations: DeclarationState {
                types: library.types,
                classes: BTreeMap::new(),
                members: library.members,
                vector: library.vector,
                signatures: library.signatures,
                member_types: BTreeMap::new(),
                method_owners: BTreeMap::new(),
                member_public: BTreeMap::new(),
            },
            interface: InterfaceState {
                ordinary_bound_sites: Vec::new(),
                implementation_members: BTreeMap::new(),
                requirements: std::collections::HashMap::new(),
                operator_dispatch: BTreeMap::new(),
                implementation_sources: BTreeMap::new(),
                prototypes: BTreeMap::new(),
                methods: std::collections::HashMap::new(),
                self_parameters: library.interface_self,
                library_identities: library.interfaces.clone(),
                identities: library.interfaces,
                implementations: library.implementations,
            },
            expressions: ExpressionState::default(),
            diagnostics: DiagnosticState {
                errors: IdStore::new(),
                roots: BTreeMap::new(),
                warnings,
            },
        }
    }

    /// Installs this file's interface environment into an isolated body solver.
    pub(crate) fn configure_solver(&self, solver: &mut crate::TypeResolver) {
        solver.set_interfaces(
            self.interface.identities.clone(),
            self.interface.implementations.clone(),
        );
        solver.set_interface_requirements(&self.interface.requirements);
    }

    /// Retains a complete frontend diagnostic and returns its recovery identity.
    pub(crate) fn add_diagnostic(&mut self, diagnostic: SourceDiagnostic) -> DiagnosticId {
        self.diagnostics.errors.push(diagnostic)
    }

    pub(crate) fn warn_existential(&mut self, ty: &DeclaredType, span: Span) {
        match ty {
            DeclaredType::App(identity, arguments) => {
                if self.interface.identities.contains(identity)
                    && !self.has_dynamic_member(identity)
                {
                    let code = &compose_error_codes::W0002_EMPTY_DYNAMIC_SURFACE;
                    let already_reported = self
                        .diagnostics
                        .warnings
                        .iter()
                        .any(|warning| warning.span == span && warning.code == Some(code));
                    if !already_reported {
                        self.diagnostics.warnings.push(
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
        self.declarations.members.iter().any(|member| {
            let owned_by_interface = matches!(
                &member.owner,
                DeclaredType::App(owner, _) if owner == identity
            );
            let requires_concrete_evidence = self.declarations.signatures[&member.symbol]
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
            self.source.ids,
            &self.declarations.types,
            &self.interface.library_identities,
            identity,
            span,
        )
    }
    pub(crate) fn check_member_access<K: SymbolKey>(&mut self, symbol: K, span: Span) {
        if self
            .declarations
            .member_public
            .get(&symbol.symbol())
            .copied()
            .unwrap_or(true)
        {
            return;
        }
        let Some(program) = &self.source.resolution.program else {
            return;
        };
        let Some(home) = self
            .source
            .resolution
            .symbol_table
            .get(symbol)
            .map(|symbol| symbol.as_ref().module_id)
        else {
            return;
        };
        let caller = self
            .source
            .resolution
            .scopes
            .iter()
            .filter_map(|scope| {
                let compose_resolve::scope::ScopeSource::Expr { module, expr } = scope.source()
                else {
                    return None;
                };
                let candidate = self.source.ids.get_span(*expr)?;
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
            .and_then(|caller| program.graph_module(caller))
            .zip(program.graph_module(home))
            .is_some_and(|(caller, home)| program.index.is_descendant(caller, home));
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
            for requirement in bound.requirements() {
                let interface = requirement.interface;
                match self.annotation_with_self(interface, generics, self_ty) {
                    DeclaredType::App(name, args) if self.interface.identities.contains(&name) => {
                        let applied = DeclaredType::App(name, args);
                        if !requirement.is_concrete {
                            self.interface.ordinary_bound_sites.push((
                                subject.clone(),
                                applied.clone(),
                                interface.span(),
                            ));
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

    fn declare_interface(&mut self, item: InterfaceDecl<'_>) {
        let name = item.name();
        if let Some(symbol) = self.symbol(name.span()) {
            let identity = self.source_identity(symbol, name.as_str());
            self.interface.identities.insert(identity.clone());
            let self_parameter = self
                .source
                .resolution
                .symbol_table
                .type_parameter_id(symbol)
                .expect("interface Self binder");
            self.interface
                .self_parameters
                .insert(identity.clone(), self_parameter);
            let parameters = item
                .type_args()
                .into_iter()
                .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                .filter_map(|ty| self.type_parameter(ty.ident().span()))
                .map(DeclaredType::Param)
                .collect();
            self.declarations
                .types
                .insert(symbol, DeclaredType::App(identity, parameters));
        }
    }

    fn define_interface(&mut self, item: InterfaceDecl<'_>) {
        let Some(owner) = self
            .symbol(item.name().span())
            .and_then(|s| self.declarations.types.get(&s))
            .cloned()
        else {
            return;
        };
        let DeclaredType::App(identity, arguments) = &owner else {
            return;
        };
        let mut methods = Vec::new();
        let self_parameter = self.interface.self_parameters[identity];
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
        self.interface.requirements.insert(
            identity.clone(),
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
                methods.push(symbol);
            }
        }
        self.interface.methods.insert(identity.clone(), methods);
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
        self.collect_method(method, parameters, self_ty, false);
        let symbol = method
            .try_name()
            .and_then(|name| self.function(name.span()))?;
        let signature = self
            .declarations
            .signatures
            .get_mut(&symbol)
            .expect("collected method");
        signature.bounds.extend_from_slice(interface_bounds);
        signature.bounds.push((
            self_ty.clone(),
            owner.clone(),
            if method.is_concrete() {
                compose_typeinfo::EvidenceMode::Concrete
            } else {
                compose_typeinfo::EvidenceMode::Dynamic
            },
        ));
        self.interface
            .prototypes
            .insert(symbol, method.to_untyped().clone());
        let associated = !method.params().children().next().is_some_and(|parameter| {
            parameter.name().is_some_and(|name| name.as_str() == "self")
                && parameter.type_annotation().is_none()
        });
        let signature = &self.declarations.signatures[&symbol];
        let restricted = associated
            || method.type_args().items().next().is_some()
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
        self.declarations
            .member_public
            .insert(symbol.symbol(), true);
        self.declarations
            .members
            .retain(|member| member.symbol != symbol);
        self.declarations.members.push(Member {
            owner: owner.clone(),
            name: method.name().as_str().into(),
            symbol,
            receiver: if associated {
                compose_typeinfo::Receiver::Associated
            } else {
                compose_typeinfo::Receiver::Shared
            },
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
        self.diagnostics.errors[cause]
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
            self.diagnostics.errors[cause].fixes.push(fix.build());
        }
    }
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
    pub(crate) fn symbol(&self, span: Span) -> Option<SymbolId> {
        self.source
            .resolution
            .expr_to_symbol
            .get(&self.id(span))
            .map(|symbol| self.source.resolution.symbol_table.canonical(*symbol))
    }

    pub(crate) fn type_parameter(&self, span: Span) -> Option<TypeParameterId> {
        self.source
            .resolution
            .symbol_table
            .type_parameter_id(self.symbol(span)?)
    }

    pub(crate) fn function(&self, span: Span) -> Option<FunctionId> {
        self.source
            .resolution
            .symbol_table
            .function_id(self.symbol(span)?)
    }

    fn field(&self, span: Span) -> Option<FieldId> {
        self.source
            .resolution
            .symbol_table
            .field_id(self.symbol(span)?)
    }

    fn source_identity(&self, symbol: SymbolId, fallback: &str) -> compose_typeinfo::TypeName {
        let name = self
            .source
            .resolution
            .program
            .as_ref()
            .and_then(|program| {
                program
                    .declaration_for_symbol(symbol)
                    .map(|declaration| program.index.qualified_name(declaration))
            })
            .unwrap_or_else(|| fallback.into());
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
        let node = node.to_untyped();
        // A parser-owned hole keeps its original cause rather than being diagnosed again.
        if let Some(cause) = node
            .errors()
            .first()
            .and_then(|e| self.source.ids.get_expr_id(e.span))
            .and_then(|id| self.diagnostics.roots.get(&id))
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
            TypeForm::Missing => self.missing(&annotation, "missing type annotation"),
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
                        None => self.missing(&annotation, "missing function result type"),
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
                if let Some(cause) = self.diagnostics.roots.get(&self.id(name.span())) {
                    return DeclaredType::Unknown(*cause);
                }
                let Some(symbol) = self.symbol(name.span()) else {
                    return self.missing(&annotation, "unresolved type");
                };
                let args: Vec<_> = arguments
                    .into_iter()
                    .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                    .map(|ty| self.annotation_with_self(ty, generics, self_ty))
                    .collect();
                if args.is_empty()
                    && let Some(parameter) = self
                        .source
                        .resolution
                        .symbol_table
                        .type_parameter_id(symbol)
                        .filter(|id| generics.contains(id))
                {
                    return DeclaredType::Param(parameter);
                }
                if let Some(ty) = self.declarations.types.get(&symbol) {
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
        self.declarations.signatures.insert(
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
            .filter_map(|parameter| {
                if let TypeForm::Named {
                    name,
                    arguments: None,
                } = parameter.form()
                {
                    self.type_parameter(name.span())
                } else {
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
        self.declarations.types.insert(symbol, ty.clone());
        self.declarations.classes.insert(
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
                self.declarations.member_types.insert(symbol, ty.clone());
                self.declarations
                    .member_public
                    .insert(symbol.symbol(), field.is_public());
                Some(SourceField {
                    name: field.name().as_str().to_owned(),
                    symbol,
                    ty,
                    public: field.is_public(),
                })
            })
            .collect();
        self.declarations
            .classes
            .get_mut(&symbol)
            .expect("declared class")
            .fields = fields;
    }

    fn register_implementation(
        &mut self,
        span: Span,
        implementation: compose_typeinfo::InterfaceImplementation<DeclaredType>,
    ) -> ImplementationId {
        let id = ImplementationId::from_index(self.interface.implementations.len());
        self.interface.implementations.push(implementation);
        self.interface.implementation_sources.insert(span, id);
        id
    }

    fn collect_impl(&mut self, implementation: ImplBlock<'_>) {
        let Some(header) = self.implementation_header(implementation) else {
            return;
        };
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

    fn implementation_header(
        &mut self,
        implementation: ImplBlock<'_>,
    ) -> Option<ImplementationHeader> {
        let parameters: Vec<_> = implementation
            .type_args()
            .into_iter()
            .flat_map(compose_syntax::ast::ty::TypeArgs::items)
            .filter_map(|parameter| {
                if let TypeForm::Named {
                    name,
                    arguments: None,
                } = parameter.form()
                {
                    self.type_parameter(name.span())
                } else {
                    self.error(parameter.span(), "generic parameters must be simple names");
                    None
                }
            })
            .collect();
        let generics: BTreeSet<_> = parameters.iter().copied().collect();
        let bounds = self.bounds(implementation.bounds(), &generics);
        let owner_symbol = self.symbol(implementation.target().ident().span());
        let interface = implementation
            .interface()
            .map(|annotation| self.annotation(annotation, &generics));
        if interface.is_none() && self.source.resolution.program.is_some() {
            let impl_module =
                self.source
                    .resolution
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
                .and_then(|symbol| self.source.resolution.symbol_table.get(symbol))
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
            && owner_symbol.is_none_or(|symbol| !self.declarations.classes.contains_key(&symbol))
        {
            self.error(
                implementation.target().span(),
                "inherent impl target must be a class declared in this file",
            );
            return None;
        }
        let owner = self.annotation(implementation.target(), &generics);
        let interface = match interface {
            Some(DeclaredType::App(name, args)) if self.interface.identities.contains(&name) => {
                Some(DeclaredType::App(name, args))
            }
            Some(_) => {
                self.error(implementation.span(), "impl requires an interface");
                return None;
            }
            None => None,
        };
        if let Some(interface) = &interface
            && !self.register_source_implementation(
                implementation,
                &parameters,
                &owner,
                interface,
                &bounds,
            )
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
        parameters: &[TypeParameterId],
        owner: &DeclaredType,
        interface: &DeclaredType,
        bounds: &[crate::solver::DeclaredBound],
    ) -> bool {
        let DeclaredType::App(identity, arguments) = interface else {
            unreachable!("validated interface")
        };
        let owned_interface = self.interface.methods.contains_key(identity);
        let locals: std::collections::HashSet<_> = self
            .declarations
            .classes
            .values()
            .map(|class| class.identity.clone())
            .chain(self.interface.methods.keys().cloned())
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
        let mut constrained = BTreeSet::new();
        compose_typeinfo::coherence::parameters(owner, &mut |id| {
            constrained.insert(id);
        });
        compose_typeinfo::coherence::parameters(interface, &mut |id| {
            constrained.insert(id);
        });
        if parameters.iter().any(|id| !constrained.contains(id)) {
            self.error(implementation.span(), "implementation parameter must be constrained by its target or applied interface; a where clause alone does not constrain it");
            return false;
        }
        if self.interface.implementations.iter().any(|registered| {
            compose_typeinfo::coherence::implementations_overlap(registered, &candidate)
        }) {
            self.error(
                implementation.span(),
                "overlapping interface implementation",
            );
            return false;
        }
        self.register_implementation(implementation.span(), candidate);
        true
    }

    fn collect_implementation_methods(
        &mut self,
        implementation: ImplBlock<'_>,
        header: &ImplementationHeader,
    ) {
        for method in implementation.methods() {
            if method.try_body().is_none() {
                self.error(method.span(), "implementation method requires a body");
            }
            self.collect_method(
                method,
                &header.parameters,
                &header.owner,
                header.interface.is_none(),
            );
            if let Some(symbol) = method.try_name().and_then(|n| self.function(n.span())) {
                if let Some(signature) = self.declarations.signatures.get_mut(&symbol) {
                    signature.bounds.extend(header.bounds.clone());
                }
                if let Some(index) = self
                    .interface
                    .implementation_sources
                    .get(&implementation.span())
                {
                    self.interface
                        .implementation_members
                        .insert((*index, method.name().as_str().into()), symbol);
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
        let contracts: Vec<_> = self.declarations.members
            .iter()
            .filter(|member| matches!((&member.owner, interface), (DeclaredType::App(a, _), DeclaredType::App(b, _)) if a == b))
            .map(|member| {
                (
                    member.name.clone(),
                    self.declarations.signatures[&member.symbol].clone(),
                    member.receiver,
                    self.interface.prototypes.get(&member.symbol).cloned(),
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
            let known = self.declarations.members.iter().any(|member| {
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
        let actual = self.declarations.signatures[&symbol].clone();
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
        if DeclaredType::Fn(actual.parameters.clone(), Box::new(actual.result.clone()))
            != DeclaredType::Fn(
                expected_parameters,
                Box::new(substitute_declared_type(
                    &expected.contract.result,
                    &substitutions,
                )),
            )
            || actual_parameters.len() != method_parameters.len()
        {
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
            && let Some(self_parameter) = self.interface.self_parameters.get(identity)
        {
            substitutions.insert(*self_parameter, owner.clone());
            let template = self
                .declarations
                .types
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
        register: bool,
    ) {
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.function(name.span()) else {
            return;
        };
        self.declarations
            .method_owners
            .insert(symbol, owner.clone());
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
        let (parameters, receiver) = self.collect_method_parameters(item, owner, &generics);
        let result = match item.return_type() {
            Some(ty) => self.annotation_with_self(ty, &generics, Some(owner)),
            None => DeclaredType::Unit,
        };
        self.declarations.member_public.insert(symbol.symbol(), item.is_public() || matches!(owner, DeclaredType::App(identity, _) if self.interface.identities.contains(identity)));
        let duplicate = self
            .declarations
            .members
            .iter()
            .any(|member| member.owner == *owner && member.name == name.as_str());
        if register && duplicate {
            self.error(name.span(), "duplicate inherent member");
        } else if register {
            self.declarations.members.push(Member {
                owner: owner.clone(),
                name: name.as_str().to_owned(),
                symbol,
                receiver,
            });
        }
        let bounds = self.bounds_with_self(item.bounds(), &generics, Some(owner));
        self.declarations.signatures.insert(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
                bounds,
            },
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

    /// Assemble the independently collected checker outputs into file analysis.
    ///
    /// Frontend, declaration, and body diagnostics are merged by identity;
    /// member selections are translated into interface dispatch entries; and
    /// advisory diagnostics are filtered only after semantic checking finishes.
    fn finish(
        self,
        bodies: BTreeMap<ExprId, TypingResult>,
        declaration_diagnostics: Vec<TypeDiagnostic>,
        policy: &compose_library::diag::DiagnosticPolicy,
    ) -> FileAnalysis {
        let mut diagnostics: BTreeMap<_, _> = self
            .diagnostics
            .errors
            .iter()
            .map(|(id, diagnostic)| (id, CheckDiagnostic::Frontend(diagnostic.clone())))
            .collect();
        for body in bodies.values() {
            diagnostics.extend(body.diagnostics.iter().map(|diagnostic| {
                (
                    diagnostic.id,
                    CheckDiagnostic::Typing(Box::new(diagnostic.clone())),
                )
            }));
        }
        diagnostics.extend(
            declaration_diagnostics
                .into_iter()
                .map(|diagnostic| (diagnostic.id, CheckDiagnostic::Typing(Box::new(diagnostic)))),
        );

        let mut interface_dispatch: BTreeMap<_, _> = self
            .expressions
            .members
            .iter()
            .filter_map(|(expression, symbol)| {
                let member = self
                    .declarations
                    .members
                    .iter()
                    .find(|member| member.symbol.symbol() == *symbol)?;
                let DeclaredType::App(interface, _) = &member.owner else {
                    return None;
                };
                self.interface
                    .identities
                    .contains(interface)
                    .then(|| (*expression, interface.clone()))
            })
            .collect();
        interface_dispatch.extend(self.interface.operator_dispatch);

        let warnings = self
            .diagnostics
            .warnings
            .into_iter()
            .filter(|warning| policy.allows(warning))
            .collect();
        let class_layouts = self
            .declarations
            .classes
            .values()
            .map(ClassLayout::from_source)
            .collect();
        FileAnalysis {
            declarations: FileDeclarations {
                implementation_members: self.interface.implementation_members,
                prelude_interfaces: self.interface.library_identities,
                declared_members: self.declarations.members,
                interface_self: self.interface.self_parameters,
                type_templates: self.declarations.types,
                implementations: self.interface.implementations,
                implementation_sources: self.interface.implementation_sources,
                signatures: self.declarations.signatures,
                member_types: self.declarations.member_types,
                class_layouts,
            },
            expressions: FileExpressions {
                interface_dispatch,
                members: self.expressions.members,
                bodies,
            },
            diagnostics: FileDiagnostics {
                ordinary_bound_sites: self.interface.ordinary_bound_sites,
                errors: diagnostics,
                warnings,
            },
        }
    }
}

/// Source declarations grouped for ordered registration and later body checking.
struct SourceDeclarations<'a> {
    functions: Vec<FnItem<'a>>,
    interfaces: Vec<InterfaceDecl<'a>>,
    implementations: Vec<ImplBlock<'a>>,
    classes: Vec<ClassDecl<'a>>,
}

impl<'a> SourceDeclarations<'a> {
    /// Discover declarations across every source without descending into owned members.
    fn collect(sources: &'a [compose_syntax::Source]) -> Self {
        let mut declarations = Self {
            functions: Vec::new(),
            interfaces: Vec::new(),
            implementations: Vec::new(),
            classes: Vec::new(),
        };
        for source in sources {
            let root = source.root_node();
            collect_functions(root, &mut declarations.functions);
            collect_interfaces(root, &mut declarations.interfaces);
            collect_implementations(root, &mut declarations.implementations);
            collect_classes(root, &mut declarations.classes);
        }
        declarations
    }

    /// Register declaration shapes in dependency order before any body is checked.
    fn register(&self, checker: &mut Checker<'_>) {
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
    }
}

/// Collect free functions, leaving interface and implementation members to their owners.
fn collect_functions<'a>(node: &'a SyntaxNode, out: &mut Vec<FnItem<'a>>) {
    if node.cast::<ImplBlock<'_>>().is_some() || node.cast::<InterfaceDecl<'_>>().is_some() {
        return;
    }
    if let Some(item) = node.cast() {
        out.push(item);
    }
    for child in node.children() {
        collect_functions(child, out);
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
/// suppress diagnostics that merely cascade from an earlier failure.
fn register_frontend_diagnostics(
    checker: &mut Checker<'_>,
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
        let cause = checker.diagnostics.errors.push(error.into());
        if let Some(id) = ids.get_expr_id(span) {
            checker.diagnostics.roots.insert(id, cause);
        }
    }

    if !linked_program {
        reject_unlinked_items(input.root.root_node(), checker);
    }

    for error in resolution.sink.errors() {
        let cause = checker.diagnostics.errors.push(error.clone());
        if let Some(id) = ids.get_expr_id(error.span) {
            checker.diagnostics.roots.insert(id, cause);
        }
    }
    for unresolved in &resolution.unresolved_symbols {
        if let Some(span) = ids.get_span(unresolved.expr_id) {
            let cause = checker.error(span, format!("unresolved symbol `{}`", unresolved.name));
            checker.diagnostics.roots.insert(unresolved.expr_id, cause);
        }
    }
}

/// Reject project-only syntax when checking an isolated source file.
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
        .types
        .values()
        .filter(|ty| {
            matches!(
                ty,
                DeclaredType::App(identity, _) if checker.interface.identities.contains(identity)
            )
        })
        .cloned()
        .collect();
    for conflict in compose_typeinfo::coherence::reserved_conflicts(
        interface_templates,
        &checker.interface.implementations,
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
    if main.type_args().items().next().is_some() {
        checker.error(main.span(), "`main` must not be generic");
    }
    if main.params().children().next().is_some() {
        checker.error(main.params().span(), "`main` must have no parameters");
    }
    if let Some(signature) = main
        .try_name()
        .and_then(|name| checker.function(name.span()))
        .and_then(|symbol| checker.declarations.signatures.get(&symbol))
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
                .map(|parameter| parameter.ty.clone())
                .chain(std::iter::once(signature.result.clone()))
                .collect::<Vec<_>>();
            Some((span, types, signature.bounds.clone(), true))
        })
        .chain(
            checker
                .declarations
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
        .chain(
            checker
                .interface
                .implementation_sources
                .iter()
                .map(|(span, index)| {
                    let implementation = &checker.interface.implementations[index.index()];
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
        let mut solver = crate::TypeResolver::new();
        checker.configure_solver(&mut solver);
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
        diagnostics.extend(solver.finish().diagnostics.iter().cloned());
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
    let mut checker = Checker::new(&ids, &resolution, library, input.warnings());
    register_frontend_diagnostics(&mut checker, &input, &ids, &resolution, graph.is_some());

    let declarations = SourceDeclarations::collect(sources);
    declarations.register(&mut checker);
    validate_reserved_implementations(&mut checker, &declarations, source.root_node().span());

    if let Some(graph) = graph {
        validate_entrypoint(&mut checker, graph);
    }

    let declaration_diagnostics = validate_declarations(&mut checker, &ids, &resolution);
    let bodies = check_bodies(&mut checker, &input, &declarations, graph);
    let policy = world.diagnostic_policy();
    let analysis = checker.finish(bodies, declaration_diagnostics, &policy);
    Ok(FileCheckResult {
        source: FileSource {
            expression_ids: ids,
            resolution,
        },
        declarations: analysis.declarations,
        expressions: analysis.expressions,
        messages: analysis.diagnostics,
    })
}
