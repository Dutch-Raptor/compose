//! File orchestration, declaration collection and diagnostic ownership.
use crate::storage::{IdStore, SessionId};
use crate::{
    DeclaredSignature, DeclaredType, DiagnosticId, Origin, OriginKind, TypeDiagnostic, TypingResult,
};
use compose_library::diag::FileResult;
use compose_library::{SourceDiagnostic, World};
use compose_resolve::symbol::{SymbolKind, SymbolOrigin};
use compose_resolve::{ExprId, ExprIdTable, NameResolver, ResolutionResult, SymbolId};
use compose_syntax::ast::ty::{Type as AstType, TypeForm};
use compose_syntax::ast::{AstNode, Expr, FnItem, Ident, ParamKind, Pattern};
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
    pub resolution: ResolutionResult,
    /// Signatures are independent of their bodies and of all call sites.
    pub signatures: BTreeMap<SymbolId, DeclaredSignature>,
    /// Resolved builtin member uses, including paths and method calls.
    pub members: BTreeMap<ExprId, SymbolId>,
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
pub(crate) struct Builtins {
    pub vec: SymbolId,
    pub new: SymbolId,
    pub push: SymbolId,
}

/// Shared immutable resolution and portable declarations, plus file-owned errors.
/// Every body creates its own solver; no inference state is shared through this.
pub(crate) struct Checker<'a> {
    pub ids: &'a ExprIdTable,
    pub resolution: &'a ResolutionResult,
    pub builtins: Builtins,
    pub signatures: BTreeMap<SymbolId, DeclaredSignature>,
    pub members: BTreeMap<ExprId, SymbolId>,
    pub errors: IdStore<DiagnosticId, SourceDiagnostic>,
    /// Previously reported name/parse failures, keyed by the syntax that caused them.
    pub roots: BTreeMap<ExprId, DiagnosticId>,
}

impl Checker<'_> {
    pub(crate) fn id(&self, span: Span) -> ExprId {
        self.ids
            .get_expr_id(span)
            .expect("real AST node was indexed")
    }
    pub(crate) fn origin(&self, span: Span, kind: OriginKind) -> Origin {
        Origin::new(self.id(span), span, kind)
    }
    pub(crate) fn symbol(&self, span: Span) -> Option<SymbolId> {
        self.resolution.expr_to_symbol.get(&self.id(span)).copied()
    }
    pub(crate) fn error(&mut self, span: Span, message: impl Into<String>) -> DiagnosticId {
        self.errors
            .push(SourceDiagnostic::error(span, message.into()))
    }
    pub(crate) fn missing(&mut self, node: &SyntaxNode, message: &str) -> DeclaredType {
        // A parser-owned hole keeps its original cause rather than being diagnosed again.
        if let Some(cause) = node
            .errors()
            .first()
            .and_then(|e| self.ids.get_expr_id(e.span))
            .and_then(|id| self.roots.get(&id))
        {
            return DeclaredType::Error(*cause);
        }
        DeclaredType::Error(self.error(node.span(), message))
    }
    pub(crate) fn annotation(
        &mut self,
        annotation: AstType<'_>,
        generics: &BTreeSet<SymbolId>,
    ) -> DeclaredType {
        match annotation.form() {
            TypeForm::Unit => DeclaredType::Unit,
            TypeForm::Missing => self.missing(annotation.to_untyped(), "missing type annotation"),
            TypeForm::Function { parameters, result } => DeclaredType::Fn(
                parameters
                    .items()
                    .map(|ty| self.annotation(ty, generics))
                    .collect(),
                Box::new(match result {
                    Some(ty) => self.annotation(ty, generics),
                    None => self.missing(annotation.to_untyped(), "missing function result type"),
                }),
            ),
            TypeForm::Named { name, arguments } => {
                if let Some(cause) = self.roots.get(&self.id(name.span())) {
                    return DeclaredType::Error(*cause);
                }
                let Some(symbol) = self.symbol(name.span()) else {
                    return self.missing(annotation.to_untyped(), "unresolved type");
                };
                let args: Vec<_> = arguments
                    .into_iter()
                    .flat_map(compose_syntax::ast::ty::TypeArgs::items)
                    .map(|ty| self.annotation(ty, generics))
                    .collect();
                if symbol == self.builtins.vec && args.len() == 1 {
                    return DeclaredType::Vec(Box::new(
                        args.into_iter().next().expect("one argument"),
                    ));
                }
                if generics.contains(&symbol) && args.is_empty() {
                    return DeclaredType::Param(symbol);
                }
                let resolved = self
                    .resolution
                    .symbol_table
                    .get(symbol)
                    .expect("resolved symbol exists");
                if matches!(resolved.symbol_origin, SymbolOrigin::Implicit) && args.is_empty() {
                    match name.as_str() {
                        "Int" | "int" => return DeclaredType::Int,
                        "Bool" | "bool" => return DeclaredType::Bool,
                        "Unit" | "unit" => return DeclaredType::Unit,
                        _ => {}
                    }
                }
                DeclaredType::Error(self.error(
                    annotation.span(),
                    "unsupported type, type arguments, or captured generic parameter",
                ))
            }
        }
    }

    fn collect(&mut self, item: FnItem<'_>) {
        let Some(name) = item
            .to_untyped()
            .children()
            .find_map(SyntaxNode::cast::<Ident<'_>>)
        else {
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
                    return DeclaredType::Error(self.error(
                        param.span(),
                        "only positional value parameters are supported",
                    ));
                }
                match param.type_annotation() {
                    Some(ty) => self.annotation(ty, &generics),
                    None => {
                        self.missing(param.to_untyped(), "parameter requires a type annotation")
                    }
                }
            })
            .collect();
        let result = match item.return_type() {
            Some(ty) => self.annotation(ty, &generics),
            None => self.missing(
                name.to_untyped(),
                "function requires a return type annotation",
            ),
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
}

fn functions<'a>(node: &'a SyntaxNode, out: &mut Vec<FnItem<'a>>) {
    if let Some(item) = node.cast() {
        out.push(item);
    }
    for child in node.children() {
        functions(child, out);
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
    let builtins = Builtins {
        vec: resolver.register_builtin("Vec", SymbolKind::Type),
        new: resolver.register_builtin("Vec::new", SymbolKind::Function),
        push: resolver.register_builtin("Vec::push", SymbolKind::Function),
    };
    let element = resolver.register_builtin_parameter("Item");
    let resolution = resolver.resolve();
    let mut checker = Checker {
        ids: &ids,
        resolution: &resolution,
        builtins,
        signatures: BTreeMap::new(),
        members: BTreeMap::new(),
        errors: IdStore::new(SessionId::default()),
        roots: BTreeMap::new(),
    };
    checker.signatures.insert(
        checker.builtins.new,
        DeclaredSignature {
            type_parameters: vec![element],
            parameters: vec![],
            result: DeclaredType::Vec(Box::new(DeclaredType::Param(element))),
        },
    );
    checker.signatures.insert(
        checker.builtins.push,
        DeclaredSignature {
            type_parameters: vec![element],
            parameters: vec![
                DeclaredType::Vec(Box::new(DeclaredType::Param(element))),
                DeclaredType::Param(element),
            ],
            result: DeclaredType::Unit,
        },
    );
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
    for item in &items {
        checker.collect(*item);
    }
    let mut bodies = BTreeMap::new();
    crate::body::check_module(&mut checker, source.root_node(), &mut bodies);
    for item in items {
        crate::body::check_function(&mut checker, item, &mut bodies);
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
    Ok(FileCheckResult {
        expression_ids: ids,
        resolution,
        signatures,
        members,
        bodies,
        diagnostics,
        warnings: source.warnings().into_iter().map(Into::into).collect(),
    })
}
