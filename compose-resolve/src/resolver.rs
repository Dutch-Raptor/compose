//! Stateful syntax traversal that populates resolver-owned identity tables.
//!
//! The public crate module defines the resolver's interface. This module keeps
//! the traversal state and recovery-heavy implementation together so callers do
//! not depend on its bookkeeping.

pub mod program;

use crate::expr_id::{ExprId, ExprIdTable};
use crate::module::{Module, ModuleId};
use crate::scope::{Frames, Scope, ScopeId, ScopeSource};
use crate::symbol::{Symbol, SymbolUsage};
use crate::symbol::{SymbolKind, SymbolOrigin, SymbolTable, UnresolvedSymbol};
use compose_library::diag::print_diagnostics;
use compose_library::sink::Sink;
use compose_library::{SourceDiagnostic, Value, World, error};
use compose_syntax::ast::DestructuringItem;
use compose_syntax::ast::ty::{Type, TypeForm};
use compose_syntax::ast::{
    Arg, AstNode, ClassDecl, Conditional, Expr, FnItem, ForLoop, Ident, ImplBlock, Lambda,
    MatchExpression, ModuleContents, ParamKind, Pattern, Statement, WhileLoop,
};
use compose_syntax::{Label, Span};
use compose_typeinfo::SymbolId;
use compose_utils::id::IdAllocator;
use compose_utils::{defer, trace_fn, trace_log};
use ecow::eco_format;
use fxhash::{FxHashMap, FxHashSet};
use std::ops::DerefMut;

/// Partial or complete output of name resolution.
///
/// Tables remain useful after errors so type checking and editor features can
/// recover independent symbols.
pub struct ResolutionResult {
    /// Program-owned declaration routes, absent for explicit standalone checking.
    pub program: Option<ProgramResolution>,
    /// Resolver-local modules, with the library/global module first.
    pub modules: Vec<Module>,
    /// Metadata for every allocated binding identity.
    pub symbol_table: SymbolTable,
    /// Resolution diagnostics and warnings.
    pub sink: Sink,
    /// Successfully resolved source uses.
    pub usages: Vec<SymbolUsage>,
    /// Uses retained for diagnostics or later recovery.
    pub unresolved_symbols: Vec<UnresolvedSymbol>,
    /// Completed lexical and flow scopes.
    pub scopes: Vec<Scope>,
    /// Binding selected for each resolved expression.
    pub expr_to_symbol: FxHashMap<ExprId, SymbolId>,
    /// Synthetic capture bindings introduced for each lambda expression.
    pub lambda_captures: FxHashMap<ExprId, Vec<SymbolId>>,
}

#[derive(Clone)]
/// Declaration index and symbol identities for a linked module graph.
pub struct ProgramResolution {
    /// Immutable declaration and import routes.
    pub index: program::ProgramIndex,
    /// Symbol identity corresponding to each indexed declaration.
    symbols: std::collections::BTreeMap<program::DeclarationId, SymbolId>,
    /// Distinct explicit alias bindings, keyed by their declaration name span.
    pub alias_symbols: std::collections::BTreeMap<Span, SymbolId>,
    /// Project-graph identity corresponding to each resolver-local module.
    graph_modules: FxHashMap<ModuleId, compose_project::ModuleId>,
    /// Resolver-local identity corresponding to each project-graph module.
    resolver_modules: FxHashMap<compose_project::ModuleId, ModuleId>,
}

struct LambdaFrame {
    /// Lambda expression that owns captures introduced in this frame.
    expression: ExprId,
    /// Lexical scope where synthetic capture bindings are installed.
    scope: ScopeId,
    /// Parameters, locals, and transitive captures owned by this lambda.
    locals: FxHashSet<SymbolId>,
    /// Synthetic binding already allocated for each captured source binding.
    captures: FxHashMap<SymbolId, SymbolId>,
}

/// Stateful resolver for one expression table and world snapshot.
pub struct NameResolver<'a, 'w> {
    /// Metadata for every binding allocated during this traversal.
    symbol_table: SymbolTable,
    /// Preallocated syntax identities shared with downstream semantic phases.
    expr_id_table: &'a ExprIdTable,
    /// Source and library snapshot whose entrypoint is being resolved.
    world: &'w dyn World,
    /// Active lexical and flow scopes, retained as completed output.
    frames: Frames,
    /// Allocator for resolver-owned binding identities.
    symbol_ids: IdAllocator<SymbolId>,
    /// Binding selected for each successfully resolved expression.
    expr_to_symbol: FxHashMap<ExprId, SymbolId>,
    /// Resolver-local module metadata, with the global module first.
    modules: Vec<Module>,
    /// Allocator for resolver-local module identities.
    module_ids: IdAllocator<ModuleId>,
    /// Allocator for lexical and flow scope identities.
    scope_ids: IdAllocator<ScopeId>,
    /// Module containing library globals and checker-provided builtins.
    global_module: ModuleId,
    /// Module whose syntax the traversal is currently resolving.
    current_module: ModuleId,
    /// Scope containing library globals and checker-provided builtins.
    global: Scope,
    /// Failed lookups retained independently of emitted diagnostics.
    unresolved_symbols: Vec<UnresolvedSymbol>,
    /// Successful source uses retained for references and debug diagnostics.
    symbol_usage: Vec<SymbolUsage>,
    /// Resolution errors and warnings that belong to this traversal.
    sink: Sink,
    /// Whether resolution diagnostics are printed as they are finalized.
    emit_diagnostics: bool,
    /// Innermost-first lookup stack for the contextual `Self` type.
    self_types: Vec<SymbolId>,
    /// Active lambda boundaries used to synthesize transitive captures.
    lambda_frames: Vec<LambdaFrame>,
    /// Final capture bindings grouped by their owning lambda expression.
    lambda_captures: FxHashMap<ExprId, Vec<SymbolId>>,
    /// Lambda-stack depths below which named functions must not capture.
    capture_floors: Vec<usize>,
    /// Linked-program routes and predeclared symbols, when resolving a graph.
    program: Option<ProgramResolution>,
    /// Project module corresponding to `current_module` in linked mode.
    graph_module: Option<compose_project::ModuleId>,
}

impl<'a, 'w> NameResolver<'a, 'w> {
    /// Creates a resolver and seeds its global scope from the world's library.
    ///
    /// Every syntax node that will be resolved must already have an identity in
    /// `expr_id_table`.
    pub fn new(expr_id_table: &'a ExprIdTable, world: &'w dyn World) -> Self {
        let mut module_ids = IdAllocator::new();
        let mut scope_ids = IdAllocator::new();

        let first_module_id = module_ids.allocate();

        let library = world.library();
        let global_module = Module {
            name: library.global.name().clone(),
            id: first_module_id,
        };

        let module = Module {
            name: "main".into(),
            id: module_ids.allocate(),
        };
        let current_module = module.id;

        let mut instance = Self {
            symbol_table: SymbolTable::new(),
            expr_id_table,
            world,
            global: Scope::new_lexical(
                scope_ids.allocate(),
                ScopeSource::module(first_module_id),
                None,
            ),
            scope_ids,
            frames: Frames::new(),
            symbol_ids: IdAllocator::new(),
            module_ids,
            unresolved_symbols: vec![],
            global_module: first_module_id,
            current_module,
            modules: vec![global_module, module],
            symbol_usage: vec![],
            sink: Sink::default(),
            expr_to_symbol: FxHashMap::default(),
            emit_diagnostics: true,
            self_types: Vec::new(),
            lambda_frames: Vec::new(),
            lambda_captures: FxHashMap::default(),
            capture_floors: vec![0],
            program: None,
            graph_module: None,
        };

        // build the global scope
        for (name, binding) in library.global.scope().bindings() {
            let symbol_id = instance.symbol_ids.allocate();
            let value = binding.read();
            let mut symbol = Symbol::new(
                name.clone(),
                symbol_id,
                first_module_id,
                SymbolOrigin::Implicit,
            );
            symbol.with_kind(match value {
                Value::Bool(_)
                | Value::Unit(_)
                | Value::Str(_)
                | Value::Iterator(_)
                | Value::Vec(_)
                | Value::Range(_)
                | Value::Map(_)
                | Value::Box(_)
                | Value::Class(_)
                | Value::Interface(_)
                | Value::Int(_) => SymbolKind::Static,
                Value::Func(_) => SymbolKind::Function,
                Value::Type(_) => SymbolKind::Type,
                Value::Module(_) => SymbolKind::Module,
            });

            instance.global.bind(name.clone(), symbol_id);
            instance.symbol_table.insert(symbol);
        }

        for name in ["Int", "int", "Bool", "bool", "String", "Unit", "unit"] {
            instance.register_builtin(name, SymbolKind::Type);
        }
        instance
    }

    /// Register a checker-provided builtin in the global namespace, returning
    /// the same resolved identity that its uses will carry.
    pub fn register_builtin(&mut self, name: &str, kind: SymbolKind) -> SymbolId {
        let id = self.symbol_ids.allocate();
        let mut symbol = Symbol::new(name.into(), id, self.global_module, SymbolOrigin::Implicit);
        symbol.with_kind(kind);
        self.global.bind(name.into(), id);
        self.symbol_table.insert(symbol);
        id
    }

    /// Allocate a builtin's generic binder without exposing it as a global type.
    pub fn register_builtin_parameter(&mut self, name: &str) -> compose_typeinfo::TypeParameterId {
        let id = self.symbol_ids.allocate();
        let mut symbol = Symbol::new(name.into(), id, self.global_module, SymbolOrigin::Implicit);
        symbol.with_type_parameter();
        self.symbol_table.insert(symbol);
        compose_typeinfo::TypeParameterId::from_symbol(id)
    }

    /// Native declaration binders retain identity and display names across body checks.
    pub fn register_native_parameter(
        &mut self,
        parameter: compose_typeinfo::TypeParameterId,
        name: &str,
    ) {
        let id = parameter.symbol();
        let mut symbol = Symbol::new(name.into(), id, self.global_module, SymbolOrigin::Implicit);
        symbol.with_type_parameter();
        self.symbol_table.insert(symbol);
    }

    /// Register a global native callable with its function identity.
    pub fn register_builtin_function(&mut self, name: &str) -> compose_typeinfo::FunctionId {
        compose_typeinfo::FunctionId::from_symbol(self.register_builtin(name, SymbolKind::Function))
    }

    /// Allocate a native callable member without exposing it as a global name.
    pub fn register_builtin_member(&mut self, name: &str) -> compose_typeinfo::FunctionId {
        let id = self.symbol_ids.allocate();
        let mut symbol = Symbol::new(name.into(), id, self.global_module, SymbolOrigin::Implicit);
        symbol.with_kind(SymbolKind::Function);
        self.symbol_table.insert(symbol);
        compose_typeinfo::FunctionId::from_symbol(id)
    }

    /// Enables or suppresses immediate unbound-name diagnostics.
    ///
    /// Unresolved records are retained in either mode.
    pub const fn set_emit_diagnostics(&mut self, emit_diagnostics: bool) {
        self.emit_diagnostics = emit_diagnostics;
    }

    const fn current_module_id(&self) -> ModuleId {
        self.current_module
    }

    fn expr_id(&self, span: Span) -> ExprId {
        self.expr_id_table
            .get_expr_id(span)
            .expect("span must exist in exprId table")
    }

    fn bind_ident_lexical(&mut self, ident: Ident<'_>, origin: SymbolOrigin) -> &mut Symbol {
        let name = ident.get();

        let symbol = Symbol::new(
            name.clone(),
            self.symbol_ids.allocate(),
            self.current_module_id(),
            origin,
        );
        self.bind_symbol_lexical(symbol)
    }

    fn bind_symbol_lexical(&mut self, symbol: Symbol) -> &mut Symbol {
        trace_log!("binding symbol {symbol:?} in lexical scope");

        if self.lambda_frames.len() > *self.capture_floors.last().unwrap_or(&0)
            && let Some(frame) = self.lambda_frames.last_mut()
        {
            frame.locals.insert(symbol.symbol_id);
        }

        if let Some(expr_id) = symbol.symbol_origin.expr_id() {
            self.expr_to_symbol.insert(expr_id, symbol.symbol_id);
        }

        self.frames
            .bind_lexical(symbol.name.clone(), symbol.symbol_id);
        self.symbol_table.insert(symbol)
    }

    fn declare_member(
        &mut self,
        ident: Ident<'_>,
        kind: SymbolKind,
        documentation: Option<ecow::EcoString>,
    ) {
        let expr_id = self.expr_id(ident.span());
        let mut symbol = Symbol::new(
            ident.get().clone(),
            self.symbol_ids.allocate(),
            self.current_module_id(),
            SymbolOrigin::Local(expr_id),
        );
        symbol.with_kind(kind).with_documentation(documentation);
        self.expr_to_symbol.insert(expr_id, symbol.symbol_id);
        self.symbol_table.insert(symbol);
    }

    fn get(&self, name: impl AsRef<str>) -> Option<SymbolId> {
        let name = name.as_ref();

        self.frames
            .get(name)
            .or_else(|| {
                let program = self.program.as_ref()?;
                let module = self.graph_module?;
                let declaration = program.index.resolve_path(module, &[name]).ok()?;
                Some(
                    program
                        .binding_symbol(module, name)
                        .unwrap_or_else(|| program.symbol(declaration)),
                )
            })
            .or_else(|| self.global.get(name))
    }

    fn symbol(&self, id: SymbolId) -> &Symbol {
        self.symbol_table.get(id).expect("symbol must exist")
    }

    fn bind_ident_flow(&mut self, ident: Ident<'_>) -> &mut Symbol {
        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");
        let name = ident.get();

        let symbol = Symbol::new(
            name.clone(),
            self.symbol_ids.allocate(),
            self.current_module_id(),
            SymbolOrigin::Flow(expr_id),
        );

        self.bind_symbol_flow(symbol)
    }

    fn bind_symbol_flow(&mut self, symbol: Symbol) -> &mut Symbol {
        trace_log!("binding symbol {symbol:?} in flow");

        if self.lambda_frames.len() > *self.capture_floors.last().unwrap_or(&0)
            && let Some(frame) = self.lambda_frames.last_mut()
        {
            frame.locals.insert(symbol.symbol_id);
        }

        if let Some(expr_id) = symbol.symbol_origin.expr_id() {
            self.expr_to_symbol.insert(expr_id, symbol.symbol_id);
        }

        self.frames
            .bind_flow(symbol.name.clone(), symbol.symbol_id)
            .expect("must be in flow scope when calling bind_symbol_flow");

        self.symbol_table.insert(symbol)
    }

    fn capture_symbol(&mut self, mut source: SymbolId, name: &ecow::EcoString) -> SymbolId {
        let floor = *self.capture_floors.last().unwrap_or(&0);
        // A symbol declared by a lambda only crosses the lambda boundaries
        // nested inside its owner. A symbol declared outside all active lambdas
        // crosses every boundary. Starting after the owning frame avoids the
        // impossible case where an outer lambda tries to capture an inner param.
        let start = self.lambda_frames[floor..]
            .iter()
            .rposition(|frame| frame.locals.contains(&source))
            .map_or(floor, |owner| floor + owner + 1);
        for index in start..self.lambda_frames.len() {
            let capturable = self.symbol_table.get(source).is_some_and(|symbol| {
                symbol.symbol_origin.should_capture()
                    && matches!(symbol.symbol_kind, SymbolKind::Local | SymbolKind::Param)
            });
            if !capturable {
                continue;
            }
            if let Some(existing) = self.lambda_frames[index].captures.get(&source).copied() {
                source = existing;
                continue;
            }

            let capture = self.symbol_ids.allocate();
            let expression = self.lambda_frames[index].expression;
            let scope = self.lambda_frames[index].scope;
            let symbol = Symbol::new(
                name.clone(),
                capture,
                self.current_module_id(),
                SymbolOrigin::Capture {
                    capture_decl: expression,
                    source,
                },
            );
            self.frames
                .bind_in_lexical(scope, name.clone(), symbol.symbol_id);
            self.symbol_table.insert(symbol);
            self.lambda_frames[index].captures.insert(source, capture);
            self.lambda_frames[index].locals.insert(capture);
            self.lambda_captures
                .entry(expression)
                .or_default()
                .push(capture);
            source = capture;
        }
        source
    }

    fn record_usage(&mut self, ident: Ident<'_>) -> Result<&Symbol, &mut UnresolvedSymbol> {
        let name = ident.get();

        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");

        let resolved = if name.as_str() == "Self" {
            self.self_types.last().copied()
        } else {
            self.get(name)
        };
        match resolved {
            Some(id) => {
                let id = self.capture_symbol(id, name);
                self.symbol_usage.push(SymbolUsage {
                    symbol_id: id,
                    expr_id,
                });
                self.expr_to_symbol.insert(expr_id, id);
                trace_log!("usage of symbol {id:?} {name} in {expr_id:?}");
                Ok(self.symbol(id))
            }
            None => {
                self.unresolved_symbols.push(UnresolvedSymbol::new(
                    name.clone(),
                    expr_id,
                    *self.frames.current().source(),
                ));
                trace_log!("unresolved symbol {name} in {expr_id:?}");
                Err(self
                    .unresolved_symbols
                    .last_mut()
                    .expect("was just inserted"))
            }
        }
    }

    /// Resolves a standalone entrypoint source and returns all partial tables.
    ///
    /// # Panics
    ///
    /// Panics if the world's entrypoint is unavailable or its expression table
    /// does not cover the entrypoint syntax.
    pub fn resolve(&mut self) -> ResolutionResult {
        let source = self
            .world
            .source(self.world.entry_point())
            .expect("entry point must exist");
        let code = source
            .root_node()
            .cast::<ModuleContents<'_>>()
            .expect("Root node must be a code node");

        self.frames.enter_frame(
            self.scope_ids.allocate(),
            ScopeSource::module(self.current_module_id()),
        );

        let imports: Vec<_> = code.imports().collect();
        self.resolve_code(
            code.functions().collect(),
            code.classes().collect(),
            code.interfaces().collect(),
            code.implementations().collect(),
            Vec::new(),
            &imports,
        );

        self.frames.exit_frame();

        let mut sorted_unresolved = self.unresolved_symbols.clone();
        sorted_unresolved.sort_by(|a, b| a.expr_id.cmp(&b.expr_id));
        if self.emit_diagnostics {
            for unresolved in &self.unresolved_symbols {
                let span = self
                    .expr_id_table
                    .get_span(unresolved.expr_id)
                    .expect("span to exist");
                let name = unresolved.name.clone();

                let diag = SourceDiagnostic::error(span, eco_format!("unresolved symbol `{name}`"));
                print_diagnostics(self.world, &[diag], &[], false)
                    .expect("diagnostics must be printed");
            }

            print_diagnostics(self.world, self.sink.errors(), self.sink.warnings(), false)
                .expect("diagnostics must be printed");
        }

        let mut symbols = self.symbol_table.iter().collect::<Vec<_>>();
        symbols.sort_by_key(|(id, _)| *id);

        for (id, symbol) in symbols {
            let usages = self
                .symbol_usage
                .iter()
                .filter(|u| u.symbol_id == *id)
                .collect::<Vec<_>>();

            if matches!(symbol.symbol_origin, SymbolOrigin::Implicit) && usages.is_empty() {
                // Don't print diagnostics for implicit symbols that are not used.
                continue;
            }

            let span = symbol
                .symbol_origin
                .expr_id()
                .and_then(|id| self.expr_id_table.get_span(id))
                .unwrap_or(Span::detached());
            let name = symbol.name.clone();
            let origin = symbol.symbol_origin;

            let mut diag = SourceDiagnostic::create_note(
                span,
                eco_format!("{id:?}: `{name}`, kind: {origin:?}"),
            )
            .with_label_message("defined here");
            diag.labels.extend(usages.iter().map(|u| {
                Label::secondary(
                    self.expr_id_table
                        .get_span(u.expr_id)
                        .expect("span to exist"),
                    "usage",
                )
            }));

            if self.emit_diagnostics {
                print_diagnostics(self.world, &[diag], &[], false)
                    .expect("diagnostics must be printed");
            }
        }

        ResolutionResult {
            program: self.program.clone(),
            modules: self.modules.clone(),
            symbol_table: self.symbol_table.clone(),
            sink: self.sink.clone(),
            usages: self.symbol_usage.clone(),
            unresolved_symbols: self.unresolved_symbols.clone(),
            scopes: self.frames.to_scopes(),
            expr_to_symbol: self.expr_to_symbol.clone(),
            lambda_captures: self.lambda_captures.clone(),
        }
    }

    fn in_flow_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        let open_flow = !self.frames.in_flow();
        if open_flow {
            self.frames.enter_flow(source, self.scope_ids.allocate());
        }

        defer(self, move |this| {
            if open_flow {
                this.frames.exit_flow();
            }
        })
    }

    fn new_flow_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        self.frames.enter_flow(source, self.scope_ids.allocate());
        defer(self, |this| {
            this.frames.exit_flow();
        })
    }

    fn new_lexical_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        self.frames.enter_lexical(source, self.scope_ids.allocate());
        defer(self, |this| {
            this.frames.exit_lexical();
        })
    }

    fn resolve_type(&mut self, ident: Ident<'_>) {
        let name = ident.get();
        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");
        let symbol_id = self
            .self_types
            .last()
            .copied()
            .filter(|_| name.as_str() == "Self")
            .or_else(|| self.get(name.as_str()))
            .or_else(|| primitive_type_alias(name.as_str()).and_then(|alias| self.get(alias)));

        let Some(symbol_id) = symbol_id else {
            self.unresolved_symbols.push(UnresolvedSymbol::new(
                name.clone(),
                expr_id,
                *self.frames.current().source(),
            ));
            trace_log!("unresolved type symbol {name} in {expr_id:?}");
            return;
        };

        self.symbol_usage.push(SymbolUsage { symbol_id, expr_id });
        self.expr_to_symbol.insert(expr_id, symbol_id);
        trace_log!("usage of type symbol {symbol_id:?} {name} in {expr_id:?}");

        let symbol = self.symbol(symbol_id);

        if symbol.symbol_kind == SymbolKind::Type {
            return;
        }

        let name = symbol.name.clone();
        let origin_expr_id = symbol.symbol_origin.expr_id();
        let origin_kind = symbol.symbol_kind;
        let origin_span = origin_expr_id
            .and_then(|id| self.expr_id_table.get_span(id))
            .unwrap_or(Span::detached());

        let usage_span = ident.span();

        self.sink.error(error!(
            usage_span,
            "expected a type, but found {origin_kind} `{name}`";
            label_message: "`{name}` is used as a type here";
            label: Label::secondary(origin_span, eco_format!("`{name}` was defined here as a {origin_kind}"))
            ));
    }

    fn resolve_type_annotation(&mut self, annotation: Type<'_>) {
        match annotation.form() {
            TypeForm::Named { name, arguments } => {
                let path: Vec<_> = annotation.path().collect();
                if self.program.is_some() && path.len() > 1 {
                    self.resolve_type_path(&path);
                } else {
                    self.resolve_type(name);
                }
                if let Some(arguments) = arguments {
                    for arg in arguments.items() {
                        self.resolve_type_annotation(arg);
                    }
                }
            }
            TypeForm::Function { parameters, result } => {
                for param in parameters.items() {
                    self.resolve_type_annotation(param);
                }
                if let Some(result) = result {
                    self.resolve_type_annotation(result);
                }
            }
            TypeForm::Unit | TypeForm::Never | TypeForm::Infer | TypeForm::Missing => {}
        }
    }

    fn bind_type_param(&mut self, ty: Type<'_>) {
        if let TypeForm::Named { name, .. } = ty.form() {
            let expr_id = self.expr_id(name.span());
            self.bind_ident_lexical(name, SymbolOrigin::Param(expr_id))
                .with_type_parameter();
        }
    }

    /// Resolves names used by `pat`, invoking `bind` for each introduced binding.
    pub fn resolve_pattern(&mut self, pat: Pattern<'_>, bind: &mut impl Fn(&mut Self, Ident<'_>)) {
        match pat {
            Pattern::Single(e) => {
                if let Expr::Ident(ident) = e {
                    bind(self, ident);
                }
            }
            Pattern::PlaceHolder(_) | Pattern::LiteralPattern(_) => {}
            Pattern::Destructuring(destruct) => {
                for item in destruct.items() {
                    match item {
                        DestructuringItem::Pattern(p) => self.resolve_pattern(p, bind),
                        DestructuringItem::Named(named) => {
                            self.resolve_pattern(named.pattern(), bind);
                        }
                        DestructuringItem::Spread(s) => {
                            if let Some(ident) = s.sink_ident() {
                                bind(self, ident);
                            }
                        }
                    }
                }
            }
            Pattern::TypedPattern(typed) => {
                self.resolve_type(typed.ty());
                self.resolve_pattern(typed.pattern(), bind);
            }
        }
    }

    /// Resolves all names and nested scopes in one expression.
    ///
    /// # Panics
    ///
    /// Panics if the expression table does not contain the traversed syntax.
    pub fn resolve_expression(&mut self, expression: Expr<'_>) {
        trace_fn!("resolve expression", "expression: {}", expression.to_text());
        match expression {
            Expr::Unary(un) => self.resolve_expression(un.expr()),
            Expr::Unit(_) | Expr::Int(_) | Expr::Str(_) | Expr::Bool(_) => {}
            Expr::Ident(ident) => {
                let _ = self.record_usage(ident);
            }
            Expr::Binary(bin) => {
                // if not already in a flow scope, enter one now
                let mut self_ = self.in_flow_guard(ScopeSource::expr(
                    self.current_module_id(),
                    self.expr_id(bin.span()),
                ));

                self_.resolve_expression(bin.lhs());
                self_.resolve_expression(bin.rhs());
            }
            Expr::CodeBlock(code) => {
                let imports: Vec<_> = code.imports().collect();
                let mut self_ = self.new_lexical_guard(ScopeSource::expr(
                    self.current_module_id(),
                    self.expr_id(code.span()),
                ));
                self_.resolve_code(
                    code.items().collect(),
                    code.classes().collect(),
                    code.interfaces().collect(),
                    code.implementations().collect(),
                    code.statements().collect(),
                    &imports,
                );
            }
            Expr::FuncCall(call) => {
                for arg in call.args().items() {
                    match arg {
                        Arg::Pos(expr) => self.resolve_expression(expr),
                        Arg::Named(named) => self.resolve_expression(named.expr()),
                    }
                }

                self.resolve_expression(call.callee());
            }
            Expr::FieldAccess(access) => self.resolve_expression(access.target()),
            Expr::QualifiedType(qualified) => {
                self.resolve_type_annotation(qualified.target());
                if let Some(interface) = qualified.interface() {
                    self.resolve_type_annotation(interface);
                }
            }
            Expr::PathAccess(path) => {
                if !self.resolve_namespace_root(path.target()) {
                    self.resolve_expression(path.target());
                }
                self.resolve_module_member(path);
            }
            Expr::Parenthesized(par) => self.resolve_expression(par.expr()),
            Expr::Conditional(conditional) => self.resolve_conditional(conditional),
            Expr::WhileLoop(while_loop) => self.resolve_while_loop(while_loop),
            Expr::ForLoop(for_loop) => self.resolve_for_loop(for_loop),
            Expr::Array(arr) => {
                for item in arr.elements() {
                    self.resolve_expression(item);
                }
            }
            Expr::Range(range) => {
                if let Some(start) = range.start() {
                    self.resolve_expression(start);
                }
                if let Some(end) = range.end() {
                    self.resolve_expression(end);
                }
            }
            Expr::Lambda(lambda) => self.resolve_lambda(lambda),
            Expr::IndexAccess(idx) => {
                self.resolve_expression(idx.target());
                self.resolve_expression(idx.index());
            }
            Expr::MatchExpression(match_expression) => self.resolve_match(match_expression),
            Expr::IsExpression(is) => {
                self.resolve_expression(is.expr());
                self.resolve_pattern(is.pattern(), &mut |this, ident| {
                    this.bind_ident_flow(ident);
                });
            }
            Expr::ClassLiteral(literal) => {
                self.resolve_expression(literal.target());
                for field in literal.fields() {
                    self.resolve_expression(field.value());
                }
            }
        }
    }

    fn resolve_conditional(&mut self, conditional: Conditional<'_>) {
        {
            let source = ScopeSource::expr(
                self.current_module_id(),
                self.expr_id(conditional.condition().span()),
            );
            let mut resolver = self.new_flow_guard(source);
            resolver.resolve_expression(conditional.condition().expr());
            let source = ScopeSource::expr(
                resolver.current_module_id(),
                resolver.expr_id(conditional.consequent().span()),
            );
            let mut resolver = resolver.new_lexical_guard(source);
            resolver.resolve_expression(
                conditional
                    .consequent()
                    .cast()
                    .expect("conditional consequence should be an expression"),
            );
        }
        for alternate in conditional.cond_alternates() {
            let source = ScopeSource::expr(
                self.current_module_id(),
                self.expr_id(alternate.condition().span()),
            );
            let mut resolver = self.new_flow_guard(source);
            resolver.resolve_expression(alternate.condition().expr());
            let source = ScopeSource::expr(
                resolver.current_module_id(),
                resolver.expr_id(alternate.consequent().span()),
            );
            let mut resolver = resolver.new_lexical_guard(source);
            resolver.resolve_expression(
                alternate
                    .consequent()
                    .cast()
                    .expect("conditional alternate should be an expression"),
            );
        }
        if let Some(otherwise) = conditional.cond_else() {
            let source = ScopeSource::expr(
                self.current_module_id(),
                self.expr_id(otherwise.consequent().span()),
            );
            let mut resolver = self.new_lexical_guard(source);
            resolver.resolve_expression(
                otherwise
                    .consequent()
                    .cast()
                    .expect("conditional fallback should be an expression"),
            );
        }
    }

    fn resolve_while_loop(&mut self, while_loop: WhileLoop<'_>) {
        let source = ScopeSource::expr(self.current_module_id(), self.expr_id(while_loop.span()));
        let mut resolver = self.new_flow_guard(source);
        resolver.resolve_expression(while_loop.condition().expr());
        let source = ScopeSource::expr(
            resolver.current_module_id(),
            resolver.expr_id(while_loop.body().span()),
        );
        let mut resolver = resolver.new_lexical_guard(source);
        resolver.resolve_expression(
            while_loop
                .body()
                .cast()
                .expect("while body should be an expression"),
        );
    }

    fn resolve_for_loop(&mut self, for_loop: ForLoop<'_>) {
        let source = ScopeSource::expr(self.current_module_id(), self.expr_id(for_loop.span()));
        let mut resolver = self.new_flow_guard(source);
        resolver.resolve_expression(for_loop.iterable());
        let source = ScopeSource::expr(
            resolver.current_module_id(),
            resolver.expr_id(for_loop.body().span()),
        );
        let mut resolver = resolver.new_lexical_guard(source);
        resolver.resolve_pattern(for_loop.binding(), &mut |this, ident| {
            let expr_id = this.expr_id(ident.span());
            this.bind_ident_lexical(ident, SymbolOrigin::Local(expr_id));
        });
        resolver.resolve_expression(
            for_loop
                .body()
                .cast()
                .expect("for body should be an expression"),
        );
    }

    fn resolve_lambda(&mut self, lambda: Lambda<'_>) {
        let expression = self.expr_id(lambda.span());
        let source = ScopeSource::expr(self.current_module_id(), expression);
        let scope = self.scope_ids.allocate();
        self.frames.enter_lexical(source, scope);
        self.lambda_frames.push(LambdaFrame {
            expression,
            scope,
            locals: FxHashSet::default(),
            captures: FxHashMap::default(),
        });
        // Defaults capture the enclosing scope before any callable parameter is bound.
        for param in lambda.params().children() {
            if let Some(annotation) = param.type_annotation() {
                self.resolve_type_annotation(annotation);
            }
            if let ParamKind::Defaulted(named) = param.kind() {
                self.resolve_expression(named.expr());
            }
        }
        for param in lambda.params().children() {
            match param.kind() {
                ParamKind::Pos(pos) => {
                    self.resolve_pattern(pos, &mut |this, ident| {
                        let expr_id = this.expr_id(ident.span());
                        this.bind_ident_lexical(ident, SymbolOrigin::Param(expr_id));
                    });
                }
                ParamKind::Defaulted(named) => {
                    let origin = SymbolOrigin::Param(self.expr_id(named.name().span()));
                    self.bind_ident_lexical(named.name(), origin);
                }
            }
        }
        let imports: Vec<_> = lambda.imports().collect();
        self.resolve_code(
            lambda.items().collect(),
            lambda.classes().collect(),
            lambda.interfaces().collect(),
            lambda.implementations().collect(),
            lambda.statements().collect(),
            &imports,
        );
        self.lambda_frames.pop();
        self.frames.exit_lexical();
    }

    fn resolve_match(&mut self, match_expression: MatchExpression<'_>) {
        let source = ScopeSource::expr(
            self.current_module_id(),
            self.expr_id(match_expression.span()),
        );
        let mut resolver = self.new_flow_guard(source);
        // The matched expression may introduce flow bindings used by its arms.
        resolver.resolve_expression(match_expression.expr());
        for arm in match_expression.match_arms() {
            let source =
                ScopeSource::expr(resolver.current_module_id(), resolver.expr_id(arm.span()));
            let mut resolver = resolver.new_flow_guard(source);
            for pattern in arm.patterns() {
                resolver.resolve_pattern(pattern, &mut |this, ident| {
                    this.bind_ident_flow(ident);
                });
            }
            if let Some(guard) = arm.guard() {
                resolver.resolve_expression(guard);
            }
            let source = ScopeSource::expr(
                resolver.current_module_id(),
                resolver.expr_id(arm.expr().span()),
            );
            let mut resolver = resolver.new_lexical_guard(source);
            resolver.resolve_expression(arm.expr());
        }
    }

    fn declare_fn_items(&mut self, items: &[FnItem<'_>]) {
        for item in items {
            self.declare_fn_item(*item);
        }
    }

    fn declare_fn_item(&mut self, item: FnItem<'_>) {
        let Some(name) = item.try_name() else {
            return;
        };
        let function_expr_id = self.expr_id(name.span());
        if self.program.is_some()
            && let Some(symbol) = self.expr_to_symbol.get(&function_expr_id).copied()
        {
            self.symbol_table
                .get_mut(symbol)
                .expect("predeclared function")
                .with_documentation(item.documentation());
            self.bind_linked_ident(name, symbol);
            return;
        }
        self.bind_ident_lexical(name, SymbolOrigin::Local(function_expr_id))
            .with_kind(SymbolKind::Function)
            .with_documentation(item.documentation());
    }

    fn declare_classes(&mut self, classes: &[ClassDecl<'_>]) {
        for class in classes {
            let name = class.name();
            let id = self.expr_id(name.span());
            if self.program.is_some()
                && let Some(symbol) = self.expr_to_symbol.get(&id).copied()
            {
                self.bind_linked_ident(name, symbol);
                continue;
            }
            self.bind_ident_lexical(name, SymbolOrigin::Local(id))
                .with_kind(SymbolKind::Type);
        }
    }

    fn resolve_code(
        &mut self,
        items: Vec<FnItem<'_>>,
        classes: Vec<ClassDecl<'_>>,
        interfaces: Vec<compose_syntax::ast::InterfaceDecl<'_>>,
        implementations: Vec<ImplBlock<'_>>,
        statements: Vec<Statement<'_>>,
        imports: &[compose_syntax::ast::UseDecl<'_>],
    ) {
        self.declare_fn_items(&items);
        self.declare_classes(&classes);
        for interface in &interfaces {
            let name = interface.name();
            let id = self.expr_id(name.span());
            if self.program.is_some()
                && let Some(symbol) = self.expr_to_symbol.get(&id).copied()
            {
                self.bind_linked_ident(name, symbol);
                continue;
            }
            self.bind_ident_lexical(name, SymbolOrigin::Local(id))
                .with_kind(SymbolKind::Type);
        }
        self.resolve_imports(imports);
        for interface in interfaces {
            let owner = self.expr_to_symbol[&self.expr_id(interface.name().span())];
            self.symbol_table
                .get_mut(owner)
                .expect("declared interface")
                .with_type_parameter();
            let source =
                ScopeSource::expr(self.current_module_id(), self.expr_id(interface.span()));
            let mut scope = self.new_lexical_guard(source);
            if let Some(parameters) = interface.type_args() {
                for parameter in parameters.items() {
                    scope.bind_type_param(parameter);
                }
            }
            scope.self_types.push(owner);
            for bound in interface.bounds() {
                scope.resolve_type_annotation(bound.subject());
                for applied in bound.interfaces() {
                    scope.resolve_type_annotation(applied);
                }
            }
            let methods: Vec<_> = interface.methods().collect();
            scope.declare_fn_items(&methods);
            for method in methods {
                scope.resolve_fn_item(method);
            }
            scope.self_types.pop();
        }

        for item in items {
            self.resolve_fn_item(item);
        }
        for class in classes {
            self.resolve_class(class);
        }
        for implementation in implementations {
            self.resolve_impl(implementation);
        }

        if statements
            .iter()
            .all(|statement| !compose_syntax::ast::body_is_malformed(statement.to_untyped()))
        {
            for statement in statements {
                self.resolve_statement(statement);
            }
        }
    }

    fn resolve_impl(&mut self, implementation: ImplBlock<'_>) {
        let source = ScopeSource::expr(
            self.current_module_id(),
            self.expr_id(implementation.span()),
        );
        let mut self_ = self.new_lexical_guard(source);
        if let Some(parameters) = implementation.type_args() {
            for parameter in parameters.items() {
                self_.bind_type_param(parameter);
            }
        }
        if let Some(interface) = implementation.interface() {
            self_.resolve_type_annotation(interface);
        }
        self_.resolve_type_annotation(implementation.target());
        for bound in implementation.bounds() {
            self_.resolve_type_annotation(bound.subject());
            for interface in bound.interfaces() {
                self_.resolve_type_annotation(interface);
            }
        }
        let target = implementation.target().ident();
        let Some(owner) = self_
            .expr_to_symbol
            .get(&self_.expr_id(target.span()))
            .copied()
        else {
            return;
        };
        self_.self_types.push(owner);
        let methods: Vec<_> = implementation.methods().collect();
        self_.declare_fn_items(&methods);
        for method in methods {
            self_.resolve_fn_item(method);
        }
        self_.self_types.pop();
    }

    fn resolve_class(&mut self, class: ClassDecl<'_>) {
        let source = ScopeSource::expr(self.current_module_id(), self.expr_id(class.span()));
        let mut self_ = self.new_lexical_guard(source);
        if let Some(parameters) = class.type_args() {
            for parameter in parameters.items() {
                self_.bind_type_param(parameter);
            }
        }
        for field in class.fields() {
            self_.declare_member(field.name(), SymbolKind::Field, field.documentation());
            self_.resolve_type_annotation(field.ty());
        }
    }

    fn resolve_fn_item(&mut self, item: FnItem<'_>) {
        self.capture_floors.push(self.lambda_frames.len());
        let source = ScopeSource::expr(self.current_module_id(), self.expr_id(item.span()));
        let mut self_ = self.new_lexical_guard(source);

        for ty in item.type_args().items() {
            self_.bind_type_param(ty);
        }

        for bound in item.bounds() {
            self_.resolve_type_annotation(bound.subject());
            for interface in bound.interfaces() {
                self_.resolve_type_annotation(interface);
            }
        }
        for param in item.params().children() {
            if let Some(annotation) = param.type_annotation() {
                self_.resolve_type_annotation(annotation);
            }

            if let ParamKind::Defaulted(named) = param.kind() {
                self_.resolve_expression(named.expr());
            }
        }

        if let Some(return_type) = item.return_type() {
            self_.resolve_type_annotation(return_type);
        }

        for param in item.params().children() {
            match param.kind() {
                ParamKind::Pos(pattern) => {
                    self_.resolve_pattern(pattern, &mut |this, ident| {
                        let expr_id = this.expr_id(ident.span());
                        this.bind_ident_lexical(ident, SymbolOrigin::Param(expr_id));
                    });
                }
                ParamKind::Defaulted(named) => {
                    let origin = SymbolOrigin::Param(self_.expr_id(named.name().span()));
                    self_.bind_ident_lexical(named.name(), origin);
                }
            }
        }

        if let Some(body) = item.try_body() {
            let imports: Vec<_> = body.imports().collect();
            self_.resolve_code(
                body.items().collect(),
                body.classes().collect(),
                body.interfaces().collect(),
                body.implementations().collect(),
                body.statements().collect(),
                &imports,
            );
        }
        self_.capture_floors.pop();
    }

    /// Resolves declarations and expressions contained in one statement.
    pub fn resolve_statement(&mut self, statement: Statement<'_>) {
        match statement {
            Statement::Expr(expr) => self.resolve_expression(expr),
            Statement::Let(let_binding) => {
                let documentation = let_binding.documentation();
                if let Some(init) = let_binding.initial_value() {
                    self.resolve_expression(init);
                }

                if let Some(ty_annotation) = let_binding.type_annotation() {
                    self.resolve_type_annotation(ty_annotation);
                }

                let bindings = let_binding.pattern().bindings();
                for binding in bindings {
                    self.bind_ident_lexical(
                        binding,
                        SymbolOrigin::Local(self.expr_id(binding.span())),
                    )
                    .with_documentation(documentation.clone());
                }
            }
            Statement::Assign(assign) => {
                self.resolve_expression(assign.lhs());
                self.resolve_expression(assign.rhs());
            }
            Statement::Break(break_) => {
                if let Some(value) = break_.value() {
                    self.resolve_expression(value);
                }
            }
            Statement::Return(ret) => {
                if let Some(value) = ret.value() {
                    self.resolve_expression(value);
                }
            }
            Statement::Continue(_) | Statement::ModuleImport(_) => {}
        }
    }
}

fn primitive_type_alias(name: &str) -> Option<&'static str> {
    match name {
        "Int" | "i32" | "i64" => Some("int"),
        "Bool" => Some("bool"),
        "Str" | "str" => Some("String"),
        "Unit" | "unit" => Some("()"),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use compose_test_support::TestWorld;

    fn resolve(text: &str) -> ResolutionResult {
        let world = TestWorld::from_body(text);
        assert!(
            world.syntax_errors().is_empty(),
            "{:?}",
            world.syntax_errors()
        );
        let source = world.entrypoint_src();
        let mut expr_ids = ExprIdTable::new();
        expr_ids.visit_node(source.root_node());

        let mut resolver = NameResolver::new(&expr_ids, &world);
        resolver.set_emit_diagnostics(false);
        resolver.resolve()
    }

    #[test]
    fn resolves_fn_item_name_params_and_type_params() {
        let resolution = resolve(
            r#"
            fn id<T>(value: T) -> T {
                value
            }

            let out: Int = id(1);
            "#,
        );

        assert!(
            resolution.unresolved_symbols.is_empty(),
            "expected all fn item symbols to resolve, got {:#?}",
            resolution.unresolved_symbols
        );

        assert!(
            resolution
                .symbol_table
                .iter()
                .any(|(_, symbol)| symbol.name.as_str() == "id"
                    && symbol.symbol_kind == SymbolKind::Function),
            "expected `id` to be registered as a function"
        );
        assert!(
            resolution
                .symbol_table
                .iter()
                .any(|(_, symbol)| symbol.name.as_str() == "T"
                    && symbol.symbol_kind == SymbolKind::Type),
            "expected generic parameter `T` to be registered as a type"
        );
    }

    #[test]
    fn fn_items_are_block_scoped_and_order_independent() {
        let resolution = resolve(
            r#"
            let out: Int = {
                local(1);

                fn local(value: Int) -> Int {
                    value
                }
            };

            local(1);
            "#,
        );

        assert_eq!(
            resolution.unresolved_symbols.len(),
            1,
            "expected only the use outside the block to be unresolved, got {:#?}",
            resolution.unresolved_symbols
        );
        assert_eq!(resolution.unresolved_symbols[0].name.as_str(), "local");
    }

    #[test]
    fn typed_lookup_distinguishes_generic_and_interface_self_binders() {
        let resolution = resolve(
            r#"
            interface Named<T> { fn name(self) -> T; }
            class Box<T> { value: T }
            fn id<T>(value: T) -> T { value }
            "#,
        );
        assert!(resolution.unresolved_symbols.is_empty());
        for (_, symbol) in resolution.symbol_table.iter() {
            let binder = resolution.symbol_table.type_parameter_id(symbol.symbol_id);
            match symbol.name.as_str() {
                "T" | "Named" => {
                    let parameter = binder.expect("generic or interface Self binder");
                    assert!(resolution.symbol_table.get(parameter).is_some());
                }
                "Box" | "id" | "value" | "Int" => assert!(binder.is_none()),
                _ => {}
            }
        }
    }

    #[test]
    fn typed_lookup_checks_native_binders_and_callable_members() {
        let world = TestWorld::from_body("");
        let ids = ExprIdTable::new();
        let mut resolver = NameResolver::new(&ids, &world);
        let builtin = resolver.register_builtin_parameter("T");
        let native = compose_typeinfo::TypeParameterId::fresh();
        resolver.register_native_parameter(native, "U");
        let member = resolver.register_builtin_member("native::method");
        assert!(resolver.symbol_table.get(builtin).is_some());
        assert!(resolver.symbol_table.get(native).is_some());
        assert!(
            resolver
                .symbol_table
                .type_parameter_id(member.symbol())
                .is_none()
        );
        assert_eq!(
            resolver
                .symbol_table
                .get(member)
                .map(|s| s.metadata().symbol_kind),
            Some(SymbolKind::Function),
        );
    }

    #[test]
    fn resolves_inherent_impl_generics_self_and_method_bodies() {
        let resolution = resolve(
            r#"
            class Box<T> { value: T }
            impl<T> Box<T> {
                pub fn make(value: T) -> Self { Self { value } }
                pub fn get(self) -> T { self.value }
            }
            let value = Box::make(1).get();
            "#,
        );

        assert!(
            resolution.unresolved_symbols.is_empty(),
            "expected impl symbols to resolve, got {:#?}",
            resolution.unresolved_symbols
        );
    }
}
