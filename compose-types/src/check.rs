//! File orchestration, declaration collection and diagnostic ownership.
use crate::storage::{IdStore, SessionId};
use crate::{
    DeclaredSignature, DeclaredType, DiagnosticId, Origin, OriginKind, TypeDiagnostic, TypingResult,
};
use compose_library::diag::FileResult;
use compose_library::{SourceDiagnostic, World};
use compose_resolve::symbol::SymbolKind;
use compose_resolve::{ExprId, ExprIdTable, NameResolver, ResolutionResult, SymbolId};
use compose_syntax::ast::ty::{Type as AstType, TypeForm};
use compose_syntax::ast::{
    AstNode, ClassDecl, Expr, FnItem, ImplBlock, InterfaceDecl, ParamKind, Pattern,
};
use compose_syntax::{Span, SyntaxNode};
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
    /// Interface contracts selected for member dispatch, keyed by source use.
    pub interface_dispatch: BTreeMap<ExprId, compose_typeinfo::TypeName>,
    /// Real syntax identities shared by resolution and all body tables.
    pub expression_ids: ExprIdTable,
    /// Symbol identities and their source usages, including unresolved names.
    /// Resolved names and scopes used during lowering.
    pub resolution: ResolutionResult,
    /// Signatures are independent of their bodies and of all call sites.
    pub signatures: BTreeMap<SymbolId, DeclaredSignature>,
    /// Resolved member uses, including fields, paths, and method calls.
    pub members: BTreeMap<ExprId, SymbolId>,
    /// Declared source field types keyed by their member identity.
    pub member_types: BTreeMap<SymbolId, DeclaredType>,
    /// Module and function bodies keyed by their actual syntax identity.
    pub bodies: BTreeMap<ExprId, TypingResult>,
    /// File-wide lookup for every cause, including imported declaration errors.
    pub diagnostics: BTreeMap<DiagnosticId, CheckDiagnostic>,
    /// Non-fatal parser warnings, kept separate from errors.
    pub warnings: Vec<SourceDiagnostic>,
}

impl FileCheckResult {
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
                    d.to_source_diagnostic_with_symbols(&self.resolution.symbol_table)
                }
            })
            .collect();
        diagnostics.sort_by_key(|d| d.span.range().map(|r| (r.start, r.end)));
        diagnostics
    }
}

/// Member discovery is an adapter concern; the solver sees callable signatures.
pub(crate) struct Member {
    /// The declaration template used to match the receiver type.
    pub owner: DeclaredType,
    /// Source-visible member spelling.
    pub name: String,
    /// Resolved identity indexing the member's callable signature.
    pub symbol: SymbolId,
    /// Required access to the receiver, or an associated call.
    pub receiver: compose_typeinfo::Receiver,
}

#[derive(Clone)]
pub(crate) struct SourceField {
    pub name: String,
    pub symbol: SymbolId,
    pub ty: DeclaredType,
    #[allow(dead_code)]
    pub public: bool,
}

#[derive(Clone)]
pub(crate) struct SourceClass {
    pub identity: compose_typeinfo::TypeName,
    pub parameters: Vec<SymbolId>,
    pub ty: DeclaredType,
    pub fields: Vec<SourceField>,
}

/// Shared immutable resolution and portable declarations, plus file-owned errors.
/// Every body creates its own solver; no inference state is shared through this.
pub(crate) struct Checker<'a> {
    member_public: BTreeMap<SymbolId, bool>,
    interface_prototypes: BTreeMap<SymbolId, SyntaxNode>,
    pub interface_methods: std::collections::HashMap<compose_typeinfo::TypeName, Vec<SymbolId>>,
    pub interfaces: std::collections::HashSet<compose_typeinfo::TypeName>,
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
    pub signatures: BTreeMap<SymbolId, DeclaredSignature>,
    pub members: BTreeMap<ExprId, SymbolId>,
    pub member_types: BTreeMap<SymbolId, DeclaredType>,
    /// File-owned frontend diagnostics imported by individual body solvers.
    pub errors: IdStore<DiagnosticId, SourceDiagnostic>,
    /// Previously reported name/parse failures, keyed by the syntax that caused them.
    pub roots: BTreeMap<ExprId, DiagnosticId>,
    pub warnings: Vec<SourceDiagnostic>,
}

impl Checker<'_> {
    pub(crate) fn check_member_access(&mut self, symbol: SymbolId, span: Span) {
        if self.member_public.get(&symbol).copied().unwrap_or(true) {
            return;
        }
        let Some(program) = &self.resolution.program else {
            return;
        };
        let Some(home) = self
            .resolution
            .symbol_table
            .get(symbol)
            .map(|symbol| symbol.module_id)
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
        generics: &BTreeSet<SymbolId>,
    ) -> Vec<(DeclaredType, compose_typeinfo::TypeName)> {
        let mut result = Vec::new();
        for bound in bounds {
            let subject = self.annotation(bound.subject(), generics);
            if !matches!(subject, DeclaredType::Param(_)) {
                self.error(
                    bound.subject().span(),
                    "where clause subject must be a type parameter",
                );
                continue;
            }
            for interface in bound.interfaces() {
                match self.annotation(interface, generics) {
                    DeclaredType::App(name, args)
                        if args.is_empty() && self.interfaces.contains(&name) =>
                    {
                        result.push((subject.clone(), name))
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
            self.types
                .insert(symbol, DeclaredType::App(identity, vec![]));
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
        let DeclaredType::App(identity, _) = &owner else {
            return;
        };
        let mut methods = Vec::new();
        for method in item.methods() {
            if method.type_args().items().next().is_some() {
                self.error(method.span(), "generic interface methods are not supported");
            }
            if method.try_body().is_some() {
                self.error(
                    method.span(),
                    "interface methods declare signatures, not bodies",
                );
            }
            self.collect_method(method, &[], &owner, true);
            if let Some(symbol) = method.try_name().and_then(|n| self.symbol(n.span())) {
                methods.push(symbol);
                self.interface_prototypes
                    .insert(symbol, method.to_untyped().clone());
            }
            let associated = !method.params().children().next().is_some_and(|param| {
                param.name().is_some_and(|name| name.as_str() == "self")
                    && param.type_annotation().is_none()
            });
            if associated {
                continue;
            }
            for param in method.params().children().skip(1) {
                if param
                    .type_annotation()
                    .is_some_and(|t| t.to_untyped().to_text().contains("Self"))
                {
                    self.error(
                        param.span(),
                        "Self outside the receiver is not existential-callable",
                    );
                }
            }
            if method
                .return_type()
                .is_some_and(|t| t.to_untyped().to_text().contains("Self"))
            {
                self.error(
                    method.span(),
                    "Self results are not existential-callable yet",
                );
            }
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
        self.resolution.expr_to_symbol.get(&self.id(span)).copied()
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
        generics: &BTreeSet<SymbolId>,
    ) -> DeclaredType {
        self.annotation_with_self(annotation, generics, None)
    }

    fn annotation_with_self(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<SymbolId>,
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
                if generics.contains(&symbol) && args.is_empty() {
                    return DeclaredType::Param(symbol);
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
        let Some(symbol) = self.symbol(name.span()) else {
            return;
        };
        let mut type_parameters = Vec::new();
        for ty in item.type_args().items() {
            match ty.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => {
                    if let Some(id) = self.symbol(name.span()) {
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
            None if self.resolution.program.is_some() => DeclaredType::Unit,
            None => self.missing(name, "function requires a return type annotation"),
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
                } => self.symbol(name.span()),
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
                let symbol = self.symbol(field.name().span())?;
                let ty = self.annotation(field.ty(), &generics);
                self.member_types.insert(symbol, ty.clone());
                self.member_public.insert(symbol, field.is_public());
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
                } => self.symbol(name.span()),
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
            Some(DeclaredType::App(name, args))
                if args.is_empty() && self.interfaces.contains(&name) =>
            {
                Some(name)
            }
            Some(_) => {
                self.error(implementation.span(), "impl requires an interface");
                return;
            }
            None => None,
        };
        if let Some(interface) = &interface {
            let owned_interface = self.interface_methods.contains_key(interface);
            let owned_target = owner_symbol.is_some_and(|s| self.classes.contains_key(&s));
            if !owned_interface && !owned_target {
                self.error(
                    implementation.span(),
                    "impl must own its interface or target type",
                );
                return;
            }
            fn overlaps(a: &DeclaredType, b: &DeclaredType) -> bool {
                match (a, b) {
                    (DeclaredType::Param(_), _) | (_, DeclaredType::Param(_)) => true,
                    (DeclaredType::App(a, x), DeclaredType::App(b, y)) => {
                        a == b && x.len() == y.len() && x.iter().zip(y).all(|(a, b)| overlaps(a, b))
                    }
                    _ => a == b,
                }
            }
            if self
                .implementations
                .iter()
                .any(|i| &i.interface == interface && overlaps(&i.target, &owner))
            {
                self.error(
                    implementation.span(),
                    "overlapping interface implementation",
                );
                return;
            }
            self.implementations
                .push(compose_typeinfo::InterfaceImplementation {
                    interface: interface.clone(),
                    target: owner.clone(),
                    bounds: bounds.clone(),
                });
        }
        for method in implementation.methods() {
            if method.try_body().is_none() {
                self.error(method.span(), "implementation method requires a body");
            }
            self.collect_method(method, &impl_parameters, &owner, interface.is_none());
            if let Some(symbol) = method.try_name().and_then(|n| self.symbol(n.span())) {
                if let Some(signature) = self.signatures.get_mut(&symbol) {
                    signature.bounds.extend(bounds.clone());
                }
            }
        }
        if let Some(interface) = interface {
            let contracts: Vec<_> = self
                .library_members
                .iter()
                .filter(|m| m.owner == DeclaredType::App(interface.clone(), vec![]))
                .map(|m| {
                    (
                        m.name.clone(),
                        self.signatures[&m.symbol].clone(),
                        m.receiver,
                        self.interface_prototypes.get(&m.symbol).cloned(),
                    )
                })
                .collect();
            for (name, mut contract, receiver, prototype) in contracts {
                // Associated functions are not dynamically dispatched. Resolve
                // their Self annotations against this implementation target.
                if receiver == compose_typeinfo::Receiver::Associated {
                    if let Some(prototype) = prototype.as_ref().and_then(|n| n.cast::<FnItem<'_>>())
                    {
                        for (parameter, syntax) in contract
                            .parameters
                            .iter_mut()
                            .zip(prototype.params().children())
                        {
                            if let Some(annotation) = syntax.type_annotation() {
                                parameter.ty = self.annotation_with_self(
                                    annotation,
                                    &BTreeSet::new(),
                                    Some(&owner),
                                );
                            }
                        }
                        if let Some(annotation) = prototype.return_type() {
                            contract.result = self.annotation_with_self(
                                annotation,
                                &BTreeSet::new(),
                                Some(&owner),
                            );
                        }
                    }
                }
                let method = implementation.methods().find(|m| m.name().as_str() == name);
                let Some(method) = method else {
                    self.error(
                        implementation.span(),
                        format!("missing interface method `{name}`"),
                    );
                    continue;
                };
                let Some(symbol) = self.symbol(method.name().span()) else {
                    continue;
                };
                let actual = &self.signatures[&symbol];
                let expected: Vec<_> = contract
                    .parameters
                    .iter()
                    .enumerate()
                    .map(|(i, p)| {
                        p.map_type(
                            if i == 0 && receiver != compose_typeinfo::Receiver::Associated {
                                owner.clone()
                            } else {
                                p.ty.clone()
                            },
                        )
                    })
                    .collect();
                if DeclaredType::Fn(actual.parameters.clone(), Box::new(actual.result.clone()))
                    != DeclaredType::Fn(expected, Box::new(contract.result.clone()))
                    || actual.type_parameters.len() != impl_parameters.len()
                {
                    self.error(
                        method.span(),
                        "method does not match its interface signature",
                    );
                }
            }
            for method in implementation.methods() {
                let known = self.library_members.iter().any(|m| {
                    m.owner == DeclaredType::App(interface.clone(), vec![])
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
        impl_parameters: &[SymbolId],
        owner: &DeclaredType,
        register: bool,
    ) {
        let Some(name) = item.try_name() else {
            return;
        };
        let Some(symbol) = self.symbol(name.span()) else {
            return;
        };
        let mut type_parameters = impl_parameters.to_vec();
        for ty in item.type_args().items() {
            match ty.form() {
                TypeForm::Named {
                    name,
                    arguments: None,
                } => {
                    if let Some(id) = self.symbol(name.span()) {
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
            None if self.resolution.program.is_some() => DeclaredType::Unit,
            None => self.missing(name, "function requires a return type annotation"),
        };
        self.member_public.insert(symbol, item.is_public() || matches!(owner, DeclaredType::App(identity, _) if self.interfaces.contains(identity)));
        let duplicate = self
            .library_members
            .iter()
            .any(|member| member.owner == *owner && member.name == name.as_str());
        if register && duplicate {
            self.error(name.span(), "duplicate inherent member");
        } else if register || receiver == compose_typeinfo::Receiver::Associated {
            self.library_members.push(Member {
                owner: owner.clone(),
                name: name.as_str().to_owned(),
                symbol,
                receiver,
            });
        }
        let bounds = self.bounds(item.bounds(), &generics);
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
            .map(|(ty, interface)| (lift(ty), interface.clone()))
            .collect(),
    };

    for (name, registered) in registry.types() {
        let symbol = resolver.register_builtin(name, SymbolKind::Type);
        types.insert(symbol, lift(registered.ty()));
        for method in &registered.definition().methods {
            for parameter in &method.signature.type_parameters {
                resolver.register_native_parameter(parameter.id, &parameter.name);
            }
            let symbol = resolver.register_builtin_parameter(&format!("{name}::{}", method.name));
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
        let symbol = resolver.register_builtin(name, SymbolKind::Function);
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
        member_public: BTreeMap::new(),
        interface_prototypes: BTreeMap::new(),
        interface_methods: std::collections::HashMap::new(),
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
        implementations: registry
            .implementations()
            .iter()
            .map(|i| compose_typeinfo::InterfaceImplementation {
                interface: i.interface.clone(),
                target: lift(&i.target),
                bounds: i.bounds.iter().map(|(t, i)| (lift(t), i.clone())).collect(),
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
    for item in interface_items {
        checker.define_interface(item);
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
                .and_then(|name| checker.symbol(name.span()))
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
    let signatures = checker.signatures;
    let interface_dispatch = checker
        .members
        .iter()
        .filter_map(|(expr, symbol)| {
            let member = checker
                .library_members
                .iter()
                .find(|member| member.symbol == *symbol)?;
            let DeclaredType::App(interface, _) = &member.owner else {
                return None;
            };
            checker
                .interfaces
                .contains(interface)
                .then(|| (*expr, interface.clone()))
        })
        .collect();
    let members = checker.members;
    let member_types = checker.member_types;
    let warnings = checker.warnings;
    Ok(FileCheckResult {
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
