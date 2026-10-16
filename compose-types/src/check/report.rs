//! Immutable source, declaration, body, and diagnostic facts retained by checking.

use super::{
    BTreeMap, BTreeSet, CheckDiagnostic, ClassFieldLayout, ClassLayout, DeclarationOutput,
    DeclaredSignature, DeclaredType, DiagnosticId, ExprId, ExprIdTable, FieldId, FieldInfo,
    FunctionId, FunctionInfo, ImplementationId, InterfaceOutput, Member, Origin, OriginKind,
    ResolutionResult, SourceDiagnostic, Span, SymbolId, TypeParameterId, TypingResult,
    interface_visible,
};

/// Source identities and name-resolution output shared by every later phase.
pub struct FileSource {
    /// Real syntax identities shared by resolution and all body tables.
    expression_ids: ExprIdTable,
    /// Resolved names and scopes used during lowering.
    resolution: ResolutionResult,
}

/// Portable declarations collected independently of executable bodies.
pub struct FileDeclarations {
    types: TypeDeclarations,
    callables: CallableDeclarations,
    interfaces: InterfaceDeclarations,
    implementations: ImplementationDeclarations,
    /// Declaring identity and position of every portable generic binder.
    binders: BTreeMap<TypeParameterId, crate::GenericBinder>,
}

/// Annotation templates and storage layouts joined by field declaration identity.
struct TypeDeclarations {
    /// Portable annotation templates, including primitive and library aliases.
    templates: BTreeMap<SymbolId, DeclaredType>,
    /// Field types indexed by the same identities used in class layouts.
    fields: BTreeMap<FieldId, DeclaredType>,
    /// Source classes with fields in their logical storage order.
    classes: Vec<ClassLayout>,
}

/// Callable signatures and the lookup contracts that select those declarations.
struct CallableDeclarations {
    signatures: BTreeMap<FunctionId, DeclaredSignature>,
    /// Receiver and associated members, retaining their owning type templates.
    members: Vec<Member>,
}

/// Applied interface contracts shared by body solvers and read-only discovery.
struct InterfaceDeclarations {
    /// Immutable requirements and coherent implementation templates.
    environment: std::sync::Arc<crate::solver::InterfaceEnvironment>,
    /// Application binders and stable dynamic dispatch slots.
    layouts: std::collections::HashMap<compose_typeinfo::TypeName, crate::InterfaceLayout>,
    /// Synthetic receiver binder belonging to each interface that declares one.
    self_parameters: std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId>,
    /// Library interfaces participating in implicit lexical lookup.
    prelude: std::collections::HashSet<compose_typeinfo::TypeName>,
}

/// Implementation identities, source routes, and callable overrides retained together.
struct ImplementationDeclarations {
    /// Coherent templates in implementation identity order.
    entries: Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>>,
    /// Source declarations routed to their allocated implementation identities.
    sources: BTreeMap<Span, ImplementationId>,
    /// Source overrides selected after establishing an implementation witness.
    members: BTreeMap<(ImplementationId, String), FunctionId>,
}

/// Per-expression results produced while checking module and function bodies.
///
/// Member choices remain tied to the body and source facts that selected them.
///
/// ```
/// fn inspect(facts: &compose_types::FileExpressions) {
///     let _ = facts.members().len();
///     let _ = facts.bodies().len();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(facts: &mut compose_types::FileExpressions) {
///     facts.members().clear();
/// }
/// ```
pub struct FileExpressions {
    /// Interface contracts selected for member dispatch, keyed by source use.
    interface_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    /// Resolved member uses, including fields, paths, and method calls.
    members: BTreeMap<ExprId, SymbolId>,
    /// Module and function bodies keyed by their actual syntax identity.
    bodies: BTreeMap<ExprId, TypingResult>,
}

/// Errors, warnings, and source context retained for diagnostic presentation.
///
/// ```
/// fn inspect(facts: &compose_types::FileDiagnostics) {
///     let _ = facts.errors().len();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(facts: &mut compose_types::FileDiagnostics) {
///     facts.errors().clear();
/// }
/// ```
pub struct FileDiagnostics {
    ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
    /// File-wide lookup for every cause, including imported declaration errors.
    errors: BTreeMap<DiagnosticId, CheckDiagnostic>,
    /// Non-fatal parser warnings, kept separate from errors.
    warnings: Vec<SourceDiagnostic>,
}

/// Partial semantic output remains available even when the file has errors.
///
/// Retained indexes are read-only so declarations cannot be detached from their
/// source metadata or edited independently of their layouts and signatures.
///
/// ```
/// fn inspect(report: &compose_types::FileCheckResult) {
///     let _ = report.declarations().signatures().len();
/// }
/// ```
///
/// ```compile_fail
/// fn alter(report: &mut compose_types::FileCheckResult) {
///     report.declarations().signatures().clear();
/// }
/// ```
pub struct FileCheckResult {
    /// Source identities and resolution shared by downstream adapters.
    source: FileSource,
    /// Portable declaration information.
    declarations: FileDeclarations,
    /// Results of checking executable expressions.
    expressions: FileExpressions,
    /// Structured errors and warnings.
    messages: FileDiagnostics,
}

impl FileSource {
    /// Returns the retained expression ids without permitting replacement.
    #[must_use]
    pub const fn expression_ids(&self) -> &ExprIdTable {
        &self.expression_ids
    }
    /// Returns the retained resolution without permitting replacement.
    #[must_use]
    pub const fn resolution(&self) -> &ResolutionResult {
        &self.resolution
    }
}

impl FileDeclarations {
    /// Returns portable interface layouts by semantic identity.
    #[must_use]
    pub const fn interfaces(
        &self,
    ) -> &std::collections::HashMap<compose_typeinfo::TypeName, crate::InterfaceLayout> {
        &self.interfaces.layouts
    }
    /// Returns binder declarations, independently of their occurrence in signatures.
    #[must_use]
    pub const fn binders(&self) -> &BTreeMap<TypeParameterId, crate::GenericBinder> {
        &self.binders
    }
    /// Returns source overrides indexed by implementation and authored member name.
    #[must_use]
    pub const fn implementation_members(
        &self,
    ) -> &BTreeMap<(ImplementationId, String), FunctionId> {
        &self.implementations.members
    }
    /// Returns callable lookup contracts, including receiver and associated members.
    #[must_use]
    pub const fn declared_members(&self) -> &Vec<Member> {
        &self.callables.members
    }
    /// Returns the synthetic receiver binder declared by each interface.
    #[must_use]
    pub const fn interface_self(
        &self,
    ) -> &std::collections::HashMap<compose_typeinfo::TypeName, TypeParameterId> {
        &self.interfaces.self_parameters
    }
    /// Returns portable annotation templates indexed by resolved type symbol.
    #[must_use]
    pub const fn type_templates(&self) -> &BTreeMap<SymbolId, DeclaredType> {
        &self.types.templates
    }
    /// Returns coherent templates in stable implementation identity order.
    #[must_use]
    pub const fn implementations(
        &self,
    ) -> &Vec<compose_typeinfo::InterfaceImplementation<DeclaredType>> {
        &self.implementations.entries
    }
    /// Returns implementation identities allocated for source declarations.
    #[must_use]
    pub const fn implementation_sources(&self) -> &BTreeMap<Span, ImplementationId> {
        &self.implementations.sources
    }
    /// Returns callable signatures indexed independently of body and call sites.
    #[must_use]
    pub const fn signatures(&self) -> &BTreeMap<FunctionId, DeclaredSignature> {
        &self.callables.signatures
    }
    /// Returns declared field types indexed by field identity.
    #[must_use]
    pub const fn member_types(&self) -> &BTreeMap<FieldId, DeclaredType> {
        &self.types.fields
    }
    /// Returns source class layouts with fields in logical storage order.
    #[must_use]
    pub const fn class_layouts(&self) -> &Vec<ClassLayout> {
        &self.types.classes
    }
}

impl FileExpressions {
    /// Returns the retained interface dispatch without permitting replacement.
    #[must_use]
    pub const fn interface_dispatch(&self) -> &BTreeMap<ExprId, compose_typeinfo::TypeName> {
        &self.interface_dispatch
    }
    /// Returns the retained members without permitting replacement.
    #[must_use]
    pub const fn members(&self) -> &BTreeMap<ExprId, SymbolId> {
        &self.members
    }
    /// Returns the retained bodies without permitting replacement.
    #[must_use]
    pub const fn bodies(&self) -> &BTreeMap<ExprId, TypingResult> {
        &self.bodies
    }
}

impl FileDiagnostics {
    /// Returns the retained errors without permitting replacement.
    #[must_use]
    pub const fn errors(&self) -> &BTreeMap<DiagnosticId, CheckDiagnostic> {
        &self.errors
    }
    /// Returns the retained warnings without permitting replacement.
    #[must_use]
    pub const fn warnings(&self) -> &Vec<SourceDiagnostic> {
        &self.warnings
    }
}

impl FileCheckResult {
    /// Returns the retained source without permitting replacement.
    #[must_use]
    pub const fn source(&self) -> &FileSource {
        &self.source
    }
    /// Returns the retained declarations without permitting replacement.
    #[must_use]
    pub const fn declarations(&self) -> &FileDeclarations {
        &self.declarations
    }
    /// Returns the retained expressions without permitting replacement.
    #[must_use]
    pub const fn expressions(&self) -> &FileExpressions {
        &self.expressions
    }
    /// Returns the retained messages without permitting replacement.
    #[must_use]
    pub const fn messages(&self) -> &FileDiagnostics {
        &self.messages
    }
}

impl FileCheckResult {
    /// Join a callable declaration's metadata and signature, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    #[must_use]
    pub fn function(&self, id: FunctionId) -> Option<FunctionInfo<'_>> {
        let symbols = self.source.resolution.symbol_table();
        symbols.get(id)?;
        let canonical = FunctionId::from_symbol(symbols.canonical(id.symbol()));
        Some(FunctionInfo {
            symbol: symbols.get(canonical)?,
            signature: self.declarations.callables.signatures.get(&canonical)?,
        })
    }

    /// Join a field declaration's metadata and type, following aliases.
    /// Missing or inconsistent entries in a partial report return `None`.
    #[must_use]
    pub fn field(&self, id: FieldId) -> Option<FieldInfo<'_>> {
        let symbols = self.source.resolution.symbol_table();
        symbols.get(id)?;
        let canonical = FieldId::from_symbol(symbols.canonical(id.symbol()));
        Some(FieldInfo {
            symbol: symbols.get(canonical)?,
            ty: self.declarations.types.fields.get(&canonical)?,
        })
    }

    /// Returns the owning class layout and slot for a field declaration.
    ///
    /// Aliases are followed before matching. Missing or inconsistent entries
    /// in a partial report return `None`.
    #[must_use]
    pub fn field_layout(&self, id: FieldId) -> Option<(&ClassLayout, &ClassFieldLayout)> {
        let symbols = self.source.resolution.symbol_table();
        symbols.get(id)?;
        let canonical = FieldId::from_symbol(symbols.canonical(id.symbol()));
        self.declarations.types.classes.iter().find_map(|class| {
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
        solver.set_interface_environment(self.declarations.interfaces.environment.clone());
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
            .callables
            .members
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
        self.declarations
            .interfaces
            .self_parameters
            .contains_key(identity)
            || self.declarations.interfaces.prelude.contains(identity)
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
        self.declarations.callables.signatures[&member.symbol]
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
            &self.declarations.types.templates,
            &self.declarations.interfaces.prelude,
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
                        d.to_source_diagnostic_with_symbols(self.source.resolution.symbol_table());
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
                            let symbols = Some(self.source.resolution.symbol_table());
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

impl FileSource {
    /// Retains the resolution and syntax identity table from the same traversal.
    pub(super) const fn new(expression_ids: ExprIdTable, resolution: ResolutionResult) -> Self {
        Self {
            expression_ids,
            resolution,
        }
    }
}
impl FileDeclarations {
    /// Freezes indexes transferred by their declaration owners.
    pub(super) fn new(declarations: DeclarationOutput, interface: InterfaceOutput) -> Self {
        Self {
            types: TypeDeclarations {
                templates: declarations.types,
                fields: declarations.member_types,
                classes: declarations.class_layouts,
            },
            callables: CallableDeclarations {
                signatures: declarations.signatures,
                members: declarations.members,
            },
            interfaces: InterfaceDeclarations {
                environment: interface.environment,
                layouts: interface.layouts,
                self_parameters: interface.self_parameters,
                prelude: interface.prelude,
            },
            implementations: ImplementationDeclarations {
                entries: interface.implementations,
                sources: interface.sources,
                members: interface.members,
            },
            binders: declarations.binders,
        }
    }
}

impl FileExpressions {
    /// Freezes member selections, interface dispatch, and independently checked bodies.
    pub(super) const fn new(
        interface_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
        members: BTreeMap<ExprId, SymbolId>,
        bodies: BTreeMap<ExprId, TypingResult>,
    ) -> Self {
        Self {
            interface_dispatch,
            members,
            bodies,
        }
    }
}
impl FileDiagnostics {
    /// Freezes file-owned errors, warning policy results, and bound explanations.
    pub(super) const fn new(
        ordinary_bound_sites: Vec<(DeclaredType, DeclaredType, Span)>,
        errors: BTreeMap<DiagnosticId, CheckDiagnostic>,
        warnings: Vec<SourceDiagnostic>,
    ) -> Self {
        Self {
            ordinary_bound_sites,
            errors,
            warnings,
        }
    }
}
impl FileCheckResult {
    /// Retains one checking session's source snapshot and independently frozen outputs.
    pub(super) const fn new(
        source: FileSource,
        declarations: FileDeclarations,
        expressions: FileExpressions,
        messages: FileDiagnostics,
    ) -> Self {
        Self {
            source,
            declarations,
            expressions,
            messages,
        }
    }
}
