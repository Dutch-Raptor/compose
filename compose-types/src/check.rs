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
use compose_syntax::ast::{AstNode, ClassDecl, Expr, FnItem, ImplBlock, ParamKind, Pattern};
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
}

impl Checker<'_> {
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
            TypeForm::Missing => self.missing(annotation, "missing type annotation"),
            TypeForm::Function { parameters, result } => DeclaredType::Fn(
                parameters
                    .function_parameters()
                    .map(|parameter| {
                        compose_typeinfo::FunctionParameter::new(
                            parameter.name().map(|name| name.as_str().to_owned()),
                            self.annotation_with_self(parameter.ty(), generics, self_ty),
                        )
                    })
                    .collect(),
                Box::new(match result {
                    Some(ty) => self.annotation_with_self(ty, generics, self_ty),
                    None => self.missing(annotation, "missing function result type"),
                }),
            ),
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
        let parameters = item
            .params()
            .children()
            .map(|param| {
                if param.is_ref()
                    || !matches!(
                        param.kind(),
                        ParamKind::Pos(Pattern::Single(Expr::Ident(_)))
                    )
                {
                    return compose_typeinfo::FunctionParameter::new(
                        None,
                        DeclaredType::Unknown(self.error(
                            param.span(),
                            "only positional value parameters are supported",
                        )),
                    );
                }
                let name = match param.kind() {
                    ParamKind::Pos(Pattern::Single(Expr::Ident(name))) => {
                        param.is_mut().then(|| name.as_str().to_owned())
                    }
                    _ => None,
                };
                let ty = match param.type_annotation() {
                    Some(ty) => self.annotation(ty, &generics),
                    None => self.missing(param, "parameter requires a type annotation"),
                };
                compose_typeinfo::FunctionParameter::new(name, ty)
            })
            .collect();
        let result = match item.return_type() {
            Some(ty) => self.annotation(ty, &generics),
            None => self.missing(name, "function requires a return type annotation"),
        };
        self.signatures.insert(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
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
        let identity = compose_typeinfo::TypeName::new(name.as_str());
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
        let owner_symbol = self.symbol(implementation.target().ident().span());
        if owner_symbol.is_none_or(|symbol| !self.classes.contains_key(&symbol)) {
            self.error(
                implementation.target().span(),
                "inherent impl target must be a class declared in this file",
            );
            return;
        }
        let owner = self.annotation(implementation.target(), &generics);
        for method in implementation.methods() {
            self.collect_method(method, &impl_parameters, &owner);
        }
    }

    fn collect_method(
        &mut self,
        item: FnItem<'_>,
        impl_parameters: &[SymbolId],
        owner: &DeclaredType,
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
                if param.is_ref() || positional_name.is_none() {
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
                compose_typeinfo::FunctionParameter::new(None, ty)
            })
            .collect();
        let result = match item.return_type() {
            Some(ty) => self.annotation_with_self(ty, &generics, Some(owner)),
            None => self.missing(name, "function requires a return type annotation"),
        };
        let duplicate = self
            .library_members
            .iter()
            .any(|member| member.owner == *owner && member.name == name.as_str());
        if duplicate {
            self.error(name.span(), "duplicate inherent member");
        } else {
            self.library_members.push(Member {
                owner: owner.clone(),
                name: name.as_str().to_owned(),
                symbol,
                receiver,
            });
        }
        self.signatures.insert(
            symbol,
            DeclaredSignature {
                type_parameters,
                parameters,
                result,
            },
        );
    }
}

fn functions<'a>(node: &'a SyntaxNode, out: &mut Vec<FnItem<'a>>) {
    if node.cast::<ImplBlock<'_>>().is_some() {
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
    let source = world.source(world.entry_point())?;
    let mut ids = ExprIdTable::new();
    ids.visit_node(source.root_node());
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
            .map(|parameter| {
                compose_typeinfo::FunctionParameter::new(
                    parameter.name.clone(),
                    lift(&parameter.ty),
                )
            })
            .collect(),
        result: lift(&s.result),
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
    let resolution = resolver.resolve();
    let mut checker = Checker {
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
    };
    for error in source.root_node().errors() {
        let span = error.span;
        let cause = checker.errors.push(error.into());
        if let Some(id) = ids.get_expr_id(span) {
            checker.roots.insert(id, cause);
        }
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
    functions(source.root_node(), &mut items);
    let mut class_items = Vec::new();
    classes(source.root_node(), &mut class_items);
    for class in &class_items {
        checker.declare_class(*class);
    }
    for class in class_items {
        checker.define_class(class);
    }
    for item in &items {
        checker.collect(*item);
    }
    let mut impl_items = Vec::new();
    implementations(source.root_node(), &mut impl_items);
    for implementation in &impl_items {
        checker.collect_impl(*implementation);
    }

    let mut bodies = BTreeMap::new();
    crate::body::check_module(&mut checker, source.root_node(), &mut bodies);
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
    let members = checker.members;
    let member_types = checker.member_types;
    Ok(FileCheckResult {
        expression_ids: ids,
        resolution,
        signatures,
        members,
        member_types,
        bodies,
        diagnostics,
        warnings: source.warnings().into_iter().map(Into::into).collect(),
    })
}
