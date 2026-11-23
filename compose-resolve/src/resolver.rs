//! Stateful syntax traversal that populates resolver-owned identity tables.
//!
//! The public crate module defines the resolver's interface. This module keeps
//! the traversal state and recovery-heavy implementation together so callers do
//! not depend on its bookkeeping.

pub mod program;
mod result;
mod state;

pub use result::ResolutionResult;

use crate::expr_id::{ExprId, ExprIdTable};
use crate::module::{Module, ModuleId};
use crate::scope::{Scope, ScopeSource};
use crate::symbol::{Symbol, SymbolUsage};
use crate::symbol::{SymbolKind, SymbolOrigin, SymbolTable, UnresolvedSymbol};
use compose_library::sink::Sink;
use compose_library::{GlobalKind, ResolutionEnvironment, World, error};
use compose_syntax::ast::DestructuringItem;
use compose_syntax::ast::ty::{Type, TypeParam, TypeParams};
use compose_syntax::ast::{
    Arg, AstNode, ClassDecl, Conditional, Expr, ExtensionDecl, FnItem, ForLoop, Ident, ImplBlock,
    InterfaceDecl, Lambda, MatchExpression, ParamKind, Pattern, Statement, WhileLoop,
};
use compose_syntax::{Label, Span};
use compose_typeinfo::SymbolId;
use compose_utils::{defer, trace_fn, trace_log};
use ecow::eco_format;
use fxhash::FxHashMap;
use std::ops::DerefMut;

use state::{Captures, Modules, Scopes, Symbols};

#[derive(Clone)]
/// Declaration index and symbol identities for a linked module graph.
pub struct ProgramResolution {
    /// Immutable declaration and import routes.
    index: program::ProgramIndex,
    /// Symbol identity corresponding to each indexed declaration, and back.
    symbols: program::DeclarationSymbols,
    /// Distinct explicit alias bindings, keyed by their declaration name span.
    alias_symbols: std::collections::BTreeMap<Span, SymbolId>,
    /// Project-graph identity corresponding to each resolver-local module.
    graph_modules: FxHashMap<ModuleId, compose_project::ModuleId>,
    /// Resolver-local identity corresponding to each project-graph module.
    resolver_modules: FxHashMap<compose_project::ModuleId, ModuleId>,
}

/// Stateful resolver for one expression table and world snapshot.
pub struct NameResolver<'a, 'w> {
    /// Preallocated syntax identities shared with downstream semantic phases.
    expr_id_table: &'a ExprIdTable,
    /// Source and library snapshot whose entrypoint is being resolved.
    world: &'w dyn World,
    /// Resolver-owned binding identities and lookup results.
    symbols: Symbols,
    /// Lexical and flow scopes with their identity allocation.
    scopes: Scopes,
    /// Resolver-local and linked-program module context.
    modules: Modules,
    /// Contextual `Self` and nested callable captures.
    captures: Captures,
    /// Resolution errors and warnings that belong to this traversal.
    sink: Sink,
}

impl<'a, 'w> NameResolver<'a, 'w> {
    /// Creates a resolver and seeds its global scope from the world's library.
    ///
    /// Every syntax node that will be resolved must already have an identity in
    /// `expr_id_table`.
    pub fn new(expr_id_table: &'a ExprIdTable, world: &'w dyn World) -> Self {
        Self::with_environment(
            expr_id_table,
            world,
            &world.library().resolution_environment(),
        )
    }

    /// Creates a resolver from a value-free global namespace and source provider.
    pub fn with_environment(
        expr_id_table: &'a ExprIdTable,
        world: &'w dyn World,
        environment: &ResolutionEnvironment,
    ) -> Self {
        let modules = Modules::new(environment.name().clone());
        let global_module = modules.global();

        let mut instance = Self {
            expr_id_table,
            world,
            symbols: Symbols::new(),
            scopes: Scopes::new(global_module),
            modules,
            captures: Captures::new(),
            sink: Sink::default(),
        };

        for (name, kind) in environment.bindings() {
            let symbol_id = instance.symbols.allocate();
            let mut symbol = Symbol::new(
                name.into(),
                symbol_id,
                global_module,
                SymbolOrigin::Implicit,
            );
            symbol.with_kind(match kind {
                GlobalKind::Value => SymbolKind::Static,
                GlobalKind::Function => SymbolKind::Function,
                GlobalKind::Type => SymbolKind::Type,
                GlobalKind::Module => SymbolKind::Module,
            });

            instance.scopes.bind_global(name.into(), symbol_id);
            instance.symbols.insert(symbol);
        }

        instance
    }

    /// Register a checker-provided builtin in the global namespace, returning
    /// the same resolved identity that its uses will carry.
    ///
    /// # Panics
    ///
    /// Panics if an existing name has a different namespace kind.
    pub fn register_builtin(&mut self, name: &str, kind: SymbolKind) -> SymbolId {
        if let Some(id) = self.scopes.get_global(name) {
            assert_eq!(
                self.symbol(id).symbol_kind,
                kind,
                "builtin registration must preserve namespace kind"
            );
            return id;
        }
        let id = self.symbols.allocate();
        let mut symbol = Symbol::new(
            name.into(),
            id,
            self.modules.global(),
            SymbolOrigin::Implicit,
        );
        symbol.with_kind(kind);
        self.scopes.bind_global(name.into(), id);
        self.symbols.insert(symbol);
        id
    }

    /// Allocate a builtin's generic binder without exposing it as a global type.
    pub fn register_builtin_parameter(&mut self, name: &str) -> compose_typeinfo::TypeParameterId {
        let id = self.symbols.allocate();
        let mut symbol = Symbol::new(
            name.into(),
            id,
            self.modules.global(),
            SymbolOrigin::Implicit,
        );
        symbol.with_type_parameter();
        self.symbols.insert(symbol);
        compose_typeinfo::TypeParameterId::from_symbol(id)
    }

    /// Native declaration binders retain identity and display names across body checks.
    pub fn register_native_parameter(
        &mut self,
        parameter: compose_typeinfo::TypeParameterId,
        name: &str,
    ) {
        let id = parameter.symbol();
        let mut symbol = Symbol::new(
            name.into(),
            id,
            self.modules.global(),
            SymbolOrigin::Implicit,
        );
        symbol.with_type_parameter();
        self.symbols.insert(symbol);
    }

    /// Register a global native callable with its function identity.
    pub fn register_builtin_function(&mut self, name: &str) -> compose_typeinfo::FunctionId {
        compose_typeinfo::FunctionId::from_symbol(self.register_builtin(name, SymbolKind::Function))
    }

    /// Allocate a native callable member without exposing it as a global name.
    pub fn register_builtin_member(&mut self, name: &str) -> compose_typeinfo::FunctionId {
        let id = self.symbols.allocate();
        let mut symbol = Symbol::new(
            name.into(),
            id,
            self.modules.global(),
            SymbolOrigin::Implicit,
        );
        symbol.with_kind(SymbolKind::Function);
        self.symbols.insert(symbol);
        compose_typeinfo::FunctionId::from_symbol(id)
    }

    const fn current_module_id(&self) -> ModuleId {
        self.modules.current()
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
            self.symbols.allocate(),
            self.modules.current(),
            origin,
        );
        self.bind_symbol_lexical(symbol)
    }

    fn bind_symbol_lexical(&mut self, symbol: Symbol) -> &mut Symbol {
        trace_log!("binding symbol {symbol:?} in lexical scope");

        self.captures.record_local(symbol.symbol_id);

        if let Some(expr_id) = symbol.symbol_origin.expr_id() {
            self.symbols.bind_expression(expr_id, symbol.symbol_id);
        }

        self.scopes
            .bind_lexical(symbol.name.clone(), symbol.symbol_id);
        self.symbols.insert(symbol)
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
            self.symbols.allocate(),
            self.modules.current(),
            SymbolOrigin::Local(expr_id),
        );
        symbol.with_kind(kind).with_documentation(documentation);
        self.symbols.bind_expression(expr_id, symbol.symbol_id);
        self.symbols.insert(symbol);
    }

    fn get(&self, name: impl AsRef<str>) -> Option<SymbolId> {
        let name = name.as_ref();

        self.scopes
            .get(name)
            .or_else(|| {
                let program = self.modules.program()?;
                let module = self.modules.graph();
                let declaration = program.index().resolve_path(module, &[name]).ok()?;
                Some(
                    program
                        .binding_symbol(module, name)
                        .unwrap_or_else(|| program.symbol(declaration)),
                )
            })
            .or_else(|| self.scopes.get_global(name))
    }

    fn symbol(&self, id: SymbolId) -> &Symbol {
        self.symbols.get(id).expect("symbol must exist")
    }

    fn bind_ident_flow(&mut self, ident: Ident<'_>) -> &mut Symbol {
        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");
        let name = ident.get();

        let symbol = Symbol::new(
            name.clone(),
            self.symbols.allocate(),
            self.modules.current(),
            SymbolOrigin::Flow(expr_id),
        );

        self.bind_symbol_flow(symbol)
    }

    fn bind_symbol_flow(&mut self, symbol: Symbol) -> &mut Symbol {
        trace_log!("binding symbol {symbol:?} in flow");

        self.captures.record_local(symbol.symbol_id);

        if let Some(expr_id) = symbol.symbol_origin.expr_id() {
            self.symbols.bind_expression(expr_id, symbol.symbol_id);
        }

        self.scopes.bind_flow(symbol.name.clone(), symbol.symbol_id);

        self.symbols.insert(symbol)
    }

    fn capture_symbol(&mut self, source: SymbolId, name: &ecow::EcoString) -> SymbolId {
        self.captures.capture(
            source,
            name,
            self.modules.current(),
            &mut self.symbols,
            &mut self.scopes,
        )
    }

    fn record_usage(&mut self, ident: Ident<'_>) -> Result<&Symbol, &mut UnresolvedSymbol> {
        let name = ident.get();

        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");

        let resolved = if name.as_str() == "Self" {
            self.captures.self_type()
        } else {
            self.get(name)
        };
        match resolved {
            Some(id) => {
                let id = self.capture_symbol(id, name);
                self.symbols.record_usage(expr_id, id);
                trace_log!("usage of symbol {id:?} {name} in {expr_id:?}");
                Ok(self.symbol(id))
            }
            None => {
                let unresolved = self.symbols.record_unresolved(
                    name.clone(),
                    expr_id,
                    *self.scopes.current().source(),
                );
                trace_log!("unresolved symbol {name} in {expr_id:?}");
                Err(unresolved)
            }
        }
    }

    /// Resolves a standalone entrypoint source and returns all partial tables.
    ///
    /// The entrypoint is resolved as a one-module program rooted at `root`, so the result has
    /// the same shape as [`Self::resolve_program`]. Module declarations in the entrypoint are
    /// not loaded; imports can name only the entrypoint's own declarations.
    ///
    /// # Panics
    ///
    /// Panics if the world's entrypoint is unavailable or its expression table
    /// does not cover the entrypoint syntax.
    #[must_use]
    pub fn resolve(self) -> ResolutionResult {
        let source = self
            .world
            .source(self.world.entry_point())
            .expect("entry point must exist");
        self.resolve_program(&compose_project::ModuleGraph::standalone(source))
    }

    /// Consumes traversal state and freezes its partial resolution output.
    fn result(self) -> ResolutionResult {
        ResolutionResult::finish(self)
    }

    fn in_flow_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        let open_flow = !self.scopes.in_flow();
        if open_flow {
            self.scopes.enter_flow(source);
        }

        defer(self, move |this| {
            if open_flow {
                this.scopes.exit_flow();
            }
        })
    }

    fn new_flow_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        self.scopes.enter_flow(source);
        defer(self, |this| {
            this.scopes.exit_flow();
        })
    }

    fn new_lexical_guard(&mut self, source: ScopeSource) -> impl DerefMut<Target = Self> {
        self.scopes.enter_lexical(source);
        defer(self, |this| {
            this.scopes.exit_lexical();
        })
    }

    fn resolve_type(&mut self, ident: Ident<'_>) {
        let name = ident.get();
        let expr_id = self
            .expr_id_table
            .get_expr_id(ident.span())
            .expect("span to exist in exprId table");
        let symbol_id = self
            .captures
            .self_type()
            .filter(|_| name.as_str() == "Self")
            .or_else(|| self.get(name.as_str()))
            .or_else(|| primitive_type_alias(name.as_str()).and_then(|alias| self.get(alias)));

        let Some(symbol_id) = symbol_id else {
            self.symbols
                .record_unresolved(name.clone(), expr_id, *self.scopes.current().source());
            trace_log!("unresolved type symbol {name} in {expr_id:?}");
            return;
        };

        self.symbols.record_usage(expr_id, symbol_id);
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

    fn resolve_type_ref(&mut self, ty: Type<'_>) {
        match ty {
            Type::Named(named) => {
                let path: Vec<_> = ty.path().collect();
                if path.len() > 1 {
                    self.resolve_type_path(&path);
                } else {
                    self.resolve_type(named.ident());
                }
                if let Some(arguments) = named.args() {
                    for arg in arguments.items() {
                        self.resolve_type_ref(arg);
                    }
                    for binding in arguments.bindings() {
                        self.resolve_type_ref(binding.ty());
                    }
                }
            }
            Type::Projection(projection) => {
                self.resolve_type_ref(projection.target());
                self.resolve_type_ref(projection.interface());
            }
            Type::Function(function) => {
                for param in function.parameters().iter() {
                    self.resolve_type_ref(param.ty());
                }
                if let Some(result) = function.result() {
                    self.resolve_type_ref(result);
                }
            }
            Type::Unit(_) | Type::Never(_) | Type::Infer(_) | Type::Missing(_) => {}
        }
    }

    /// Binds every parameter of one generic declaration, then resolves their bounds.
    ///
    /// Binding comes first so a bound may mention any parameter of the same list,
    /// such as `<A: Foo<B>, B>`.
    fn bind_type_params(&mut self, parameters: TypeParams<'_>) {
        for parameter in parameters.items() {
            self.bind_type_param(parameter);
        }
        for bound in parameters.items().flat_map(TypeParam::bounds) {
            self.resolve_type_ref(bound.ty());
        }
    }

    /// Resolves the subject and interfaces of each `where` clause item.
    ///
    /// Inline bounds are skipped: [`Self::bind_type_params`] resolves them with their list.
    fn resolve_where_bounds(&mut self, bounds: Vec<compose_syntax::ast::Bound<'_>>) {
        for bound in bounds.into_iter().filter(|bound| !bound.is_inline()) {
            self.resolve_type(bound.subject());
            for interface in bound.interfaces() {
                self.resolve_type_ref(interface);
            }
        }
    }

    fn bind_type_param(&mut self, ty: TypeParam<'_>) {
        let name = ty.name();
        let expr_id = self.expr_id(name.span());
        self.bind_ident_lexical(name, SymbolOrigin::Param(expr_id))
            .with_type_parameter();
    }

    /// Resolves names used by `pat`, invoking `bind` for each introduced binding.
    fn resolve_pattern(&mut self, pat: Pattern<'_>, bind: &mut impl Fn(&mut Self, Ident<'_>)) {
        match pat {
            Pattern::Single(e) => {
                if let Expr::Ident(ident) = e {
                    bind(self, ident);
                }
            }
            // A broken pattern binds nothing; its error is already reported.
            Pattern::PlaceHolder(_) | Pattern::LiteralPattern(_) | Pattern::Error(_) => {}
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
    fn resolve_expression(&mut self, expression: Expr<'_>) {
        trace_fn!("resolve expression", "expression: {}", expression.to_text());
        match expression {
            Expr::Unary(un) => self.resolve_expression(un.expr()),
            // A broken expression names nothing; its error is already reported.
            Expr::Unit(_) | Expr::Int(_) | Expr::Str(_) | Expr::Bool(_) | Expr::Error(_) => {}
            Expr::Ident(ident) => {
                let _ = self.record_usage(ident);
            }
            Expr::Binary(bin) => {
                // if not already in a flow scope, enter one now
                let mut self_ = self.in_flow_guard(ScopeSource::expr(
                    self.modules.current(),
                    self.expr_id(bin.span()),
                ));

                self_.resolve_expression(bin.lhs());
                self_.resolve_expression(bin.rhs());
            }
            Expr::CodeBlock(code) => {
                let imports: Vec<_> = code.imports().collect();
                let mut self_ = self.new_lexical_guard(ScopeSource::expr(
                    self.modules.current(),
                    self.expr_id(code.span()),
                ));
                self_.resolve_code(
                    code.items().collect(),
                    code.classes().collect(),
                    code.interfaces().collect(),
                    code.extensions().collect(),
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
                self.resolve_type_ref(qualified.target());
                if let Some(interface) = qualified.interface() {
                    self.resolve_type_ref(interface);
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
                self.modules.current(),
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
                self.modules.current(),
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
                self.modules.current(),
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
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(while_loop.span()));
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
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(for_loop.span()));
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
        let source = ScopeSource::expr(self.modules.current(), expression);
        let scope = self.scopes.enter_lexical(source);
        self.captures.enter_lambda(expression, scope);
        // Defaults capture the enclosing scope before any callable parameter is bound.
        for param in lambda.params().children() {
            if let Some(annotation) = param.type_annotation() {
                self.resolve_type_ref(annotation);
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
            lambda.extensions().collect(),
            lambda.implementations().collect(),
            lambda.statements().collect(),
            &imports,
        );
        self.captures.exit_lambda();
        self.scopes.exit_lexical();
    }

    fn resolve_match(&mut self, match_expression: MatchExpression<'_>) {
        let source = ScopeSource::expr(
            self.modules.current(),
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
        // Module-level functions were predeclared by program linking; nested ones bind here.
        if let Some(symbol) = self.symbols.expression(function_expr_id) {
            self.symbols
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

    // A declaration without a name has a syntax error and nothing can refer to it, so it
    // declares nothing.
    fn declare_classes(&mut self, classes: &[ClassDecl<'_>]) {
        self.declare_types(classes.iter().filter_map(|class| class.try_name()));
    }

    fn declare_interfaces(&mut self, interfaces: &[InterfaceDecl<'_>]) {
        self.declare_types(
            interfaces
                .iter()
                .filter_map(|interface| interface.try_name()),
        );
    }

    fn declare_types<'b>(&mut self, names: impl IntoIterator<Item = Ident<'b>>) {
        self.declare_named(names, SymbolKind::Type);
    }

    fn declare_extensions(&mut self, extensions: &[ExtensionDecl<'_>]) {
        self.declare_named(
            extensions
                .iter()
                .filter_map(|extension| extension.try_name()),
            SymbolKind::Extension,
        );
    }

    fn declare_named<'b>(&mut self, names: impl IntoIterator<Item = Ident<'b>>, kind: SymbolKind) {
        for name in names {
            let id = self.expr_id(name.span());
            // Module-level declarations were predeclared by program linking; nested ones bind here.
            if let Some(symbol) = self.symbols.expression(id) {
                self.bind_linked_ident(name, symbol);
                continue;
            }
            self.bind_ident_lexical(name, SymbolOrigin::Local(id))
                .with_kind(kind);
        }
    }

    fn resolve_code(
        &mut self,
        items: Vec<FnItem<'_>>,
        classes: Vec<ClassDecl<'_>>,
        interfaces: Vec<compose_syntax::ast::InterfaceDecl<'_>>,
        extensions: Vec<ExtensionDecl<'_>>,
        implementations: Vec<ImplBlock<'_>>,
        statements: Vec<Statement<'_>>,
        imports: &[compose_syntax::ast::UseDecl<'_>],
    ) {
        self.declare_fn_items(&items);
        self.declare_classes(&classes);
        self.declare_interfaces(&interfaces);
        self.declare_extensions(&extensions);
        self.resolve_imports(imports);
        for interface in interfaces {
            // A nameless interface declared no symbol to resolve its members against.
            if interface.try_name().is_some() {
                self.resolve_interface(interface);
            }
        }
        for item in items {
            self.resolve_fn_item(item);
        }
        for class in classes {
            self.resolve_class(class);
        }
        for extension in extensions {
            self.resolve_extension(extension);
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

    fn resolve_interface(&mut self, interface: InterfaceDecl<'_>) {
        let owner = self
            .symbols
            .expression(self.expr_id(interface.name().span()))
            .expect("declared interface must retain its symbol");

        self.symbols
            .get_mut(owner)
            .expect("declared interface")
            .with_type_parameter();

        let source = ScopeSource::expr(self.modules.current(), self.expr_id(interface.span()));
        let mut scope = self.new_lexical_guard(source);
        if let Some(parameters) = interface.type_params() {
            scope.bind_type_params(parameters);
        }
        scope.captures.push_self_type(owner);
        scope.resolve_where_bounds(interface.bounds());

        for assoc in interface.associated_types() {
            let Some(name) = assoc.try_name() else {
                continue;
            };
            scope.declare_member(name, SymbolKind::AssociatedType, assoc.documentation());
        }

        let methods: Vec<_> = interface.methods().collect();
        scope.declare_fn_items(&methods);
        for method in methods {
            scope.resolve_fn_item(method);
        }
        scope.captures.pop_self_type();
    }

    fn resolve_impl(&mut self, implementation: ImplBlock<'_>) {
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(implementation.span()));
        let mut self_ = self.new_lexical_guard(source);
        if let Some(parameters) = implementation.type_params() {
            self_.bind_type_params(parameters);
        }
        if let Some(interface) = implementation.interface() {
            self_.resolve_type_ref(interface);
        }
        self_.resolve_type_ref(implementation.target());
        self_.resolve_where_bounds(implementation.bounds());
        let target = implementation.target().ident();
        // A missing target is a placeholder outside the tree, so it names no owner.
        let Some(owner) = self_
            .expr_id_table
            .get_expr_id(target.span())
            .and_then(|id| self_.symbols.expression(id))
        else {
            return;
        };
        self_.captures.push_self_type(owner);
        // Assignment names select interface members by name during checking, so only
        // the assigned types resolve here.
        for assignment in implementation.associated_types() {
            self_.resolve_type_ref(assignment.ty());
        }
        let methods: Vec<_> = implementation.methods().collect();
        self_.declare_fn_items(&methods);
        for method in methods {
            self_.resolve_fn_item(method);
        }
        self_.captures.pop_self_type();
    }

    fn resolve_extension(&mut self, extension: ExtensionDecl<'_>) {
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(extension.span()));
        let mut scope = self.new_lexical_guard(source);
        if let Some(parameters) = extension.type_params() {
            scope.bind_type_params(parameters);
        }
        scope.resolve_type_ref(extension.target());
        scope.resolve_where_bounds(extension.bounds());
        let target = extension.target().ident();
        let Some(owner) = scope.symbols.expression(scope.expr_id(target.span())) else {
            return;
        };
        scope.captures.push_self_type(owner);
        let methods: Vec<_> = extension.methods().collect();
        scope.declare_fn_items(&methods);
        for method in methods {
            scope.resolve_fn_item(method);
        }
        scope.captures.pop_self_type();
    }

    fn resolve_class(&mut self, class: ClassDecl<'_>) {
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(class.span()));
        let mut self_ = self.new_lexical_guard(source);
        if let Some(parameters) = class.type_params() {
            self_.bind_type_params(parameters);
        }
        for field in class.fields() {
            if let Some(name) = field.try_name() {
                self_.declare_member(name, SymbolKind::Field, field.documentation());
            }
            self_.resolve_type_ref(field.ty());
        }
    }

    fn resolve_fn_item(&mut self, item: FnItem<'_>) {
        self.captures.enter_named_function();
        let source = ScopeSource::expr(self.modules.current(), self.expr_id(item.span()));
        let mut self_ = self.new_lexical_guard(source);

        self_.bind_type_params(item.type_params());

        self_.resolve_where_bounds(item.bounds());
        for param in item.params().children() {
            if let Some(annotation) = param.type_annotation() {
                self_.resolve_type_ref(annotation);
            }

            if let ParamKind::Defaulted(named) = param.kind() {
                self_.resolve_expression(named.expr());
            }
        }

        if let Some(return_type) = item.return_type() {
            self_.resolve_type_ref(return_type);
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
                body.extensions().collect(),
                body.implementations().collect(),
                body.statements().collect(),
                &imports,
            );
        }
        self_.captures.exit_named_function();
    }

    /// Resolves declarations and expressions contained in one statement.
    fn resolve_statement(&mut self, statement: Statement<'_>) {
        match statement {
            Statement::Expr(expr) => self.resolve_expression(expr),
            Statement::Let(let_binding) => {
                let documentation = let_binding.documentation();
                if let Some(init) = let_binding.initial_value() {
                    self.resolve_expression(init);
                }

                if let Some(ty_annotation) = let_binding.type_annotation() {
                    self.resolve_type_ref(ty_annotation);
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
    #[test]
    fn static_bindings_resolve_without_execution_values_and_reuse_registration() {
        let world = compose_test_support::TestWorld::builder()
            .entrypoint("main.cmps", "fn main() { declared(); }")
            .library(compose_library::Library::empty())
            .build()
            .expect("fixture");
        let mut ids = ExprIdTable::new();
        ids.visit_node(world.entrypoint_src().root_node());
        let environment =
            ResolutionEnvironment::new("static", [("declared".into(), GlobalKind::Function)]);
        let mut resolver = NameResolver::with_environment(&ids, &world, &environment);
        let first = resolver.register_builtin("declared", SymbolKind::Function);
        assert_eq!(
            first,
            resolver.register_builtin("declared", SymbolKind::Function)
        );
        let result = resolver.resolve();
        assert!(result.unresolved_symbols().is_empty());
        assert!(
            result
                .expr_to_symbol()
                .values()
                .any(|symbol| *symbol == first)
        );
    }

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

        let resolver = NameResolver::new(&expr_ids, &world);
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
            resolution.unresolved_symbols().is_empty(),
            "expected all fn item symbols to resolve, got {:#?}",
            resolution.unresolved_symbols()
        );

        assert!(
            resolution
                .symbol_table()
                .iter()
                .any(|(_, symbol)| symbol.name.as_str() == "id"
                    && symbol.symbol_kind == SymbolKind::Function),
            "expected `id` to be registered as a function"
        );
        assert!(
            resolution
                .symbol_table()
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
            resolution.unresolved_symbols().len(),
            1,
            "expected only the use outside the block to be unresolved, got {:#?}",
            resolution.unresolved_symbols()
        );
        assert_eq!(resolution.unresolved_symbols()[0].name.as_str(), "local");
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
        assert!(resolution.unresolved_symbols().is_empty());
        for (_, symbol) in resolution.symbol_table().iter() {
            let binder = resolution
                .symbol_table()
                .type_parameter_id(symbol.symbol_id);
            match symbol.name.as_str() {
                "T" | "Named" => {
                    let parameter = binder.expect("generic or interface Self binder");
                    assert!(resolution.symbol_table().get(parameter).is_some());
                }
                "Box" | "id" | "value" | "Int" => assert!(binder.is_none()),
                _ => {}
            }
        }
    }

    #[test]
    fn typed_lookup_checks_native_binders_and_callable_members() {
        let world = TestWorld::from_body("");
        let mut ids = ExprIdTable::new();
        ids.visit_node(world.graph.root().source.root_node());
        let mut resolver = NameResolver::new(&ids, &world);
        let builtin = resolver.register_builtin_parameter("T");
        let native = compose_typeinfo::TypeParameterId::fresh();
        resolver.register_native_parameter(native, "U");
        let member = resolver.register_builtin_member("native::method");
        let resolution = resolver.resolve_program(&world.graph);
        assert!(resolution.symbol_table().get(builtin).is_some());
        assert!(resolution.symbol_table().get(native).is_some());
        assert!(
            resolution
                .symbol_table()
                .type_parameter_id(member.symbol())
                .is_none()
        );
        assert_eq!(
            resolution
                .symbol_table()
                .get(member)
                .map(|s| s.metadata().symbol_kind),
            Some(SymbolKind::Function),
        );
    }

    fn assert_resolved(resolution: &ResolutionResult) {
        assert!(
            resolution.unresolved_symbols().is_empty(),
            "{:#?}",
            resolution.unresolved_symbols()
        );
        assert!(
            resolution.sink().errors().is_empty(),
            "{:#?}",
            resolution.sink().errors()
        );
    }

    #[test]
    fn associated_type_declaration_has_a_role_checked_identity() {
        let resolution = resolve("interface Iterator { type Item; }");
        assert_resolved(&resolution);

        let table = resolution.symbol_table();
        let (symbol, _) = table
            .iter()
            .find(|(_, symbol)| symbol.name == "Item")
            .expect("declared associated type");
        let associated = table.associated_type_id(*symbol).expect("role");
        assert_eq!(associated.symbol(), *symbol);
        assert!(table.function_id(*symbol).is_none());
        assert!(table.type_parameter_id(*symbol).is_none());
    }

    #[test]
    fn associated_type_declaration_without_a_name_recovers() {
        let world = TestWorld::from_body("interface Iterator { type ; }");
        assert!(!world.syntax_errors().is_empty());
        let source = world.entrypoint_src();
        let mut ids = ExprIdTable::new();
        ids.visit_node(source.root_node());

        let resolution = NameResolver::new(&ids, &world).resolve();
        assert!(resolution.unresolved_symbols().is_empty());
    }

    #[test]
    fn associated_type_assignment_resolves_its_type_in_the_impl_scope() {
        assert_resolved(&resolve(
            "
            class Foo<T> {}
            interface Iterator { type Item; type Own; }
            impl<T> Iterator for Foo<T> { type Item = T; type Own = Self; }
            ",
        ));

        let resolution = resolve(
            "
            class Foo {}
            interface Iterator { type Item; }
            impl Iterator for Foo { type Item = Missing; }
            ",
        );
        let names: Vec<_> = resolution
            .unresolved_symbols()
            .iter()
            .map(|symbol| symbol.name.as_str())
            .collect();
        assert_eq!(names, ["Missing"]);
    }

    #[test]
    fn projection_paths_resolve_their_owner_and_leave_the_member_unbound() {
        let resolution = resolve(
            "
            interface Iterator { type Item; fn next(self) -> Self::Item; }
            fn first<T: Iterator>(iterator: T) -> T::Item { iterator.next() }
            ",
        );
        assert_resolved(&resolution);
        // `Self::Item` and `T::Item` use the declaration's name without binding to it.
        let declaration = resolution
            .symbol_table()
            .iter()
            .find(|(_, symbol)| symbol.name == "Item")
            .map(|(id, _)| *id)
            .expect("declared associated type");
        assert!(
            resolution
                .usages()
                .iter()
                .all(|usage| usage.symbol_id != declaration)
        );
    }

    #[test]
    fn qualified_projections_and_bindings_resolve_their_nested_types() {
        assert_resolved(&resolve(
            "
            interface Iterator { type Item; }
            fn first<T: Iterator>(iterator: T) -> <T as Iterator>::Item { iterator }
            fn erase(iterator: Iterator<Item = Int>) -> Iterator<Item = Int> { iterator }
            ",
        ));

        for text in [
            "interface I { type Item; } fn f(x: <Missing as I>::Item) {}",
            "interface I { type Item; } fn f<T>(x: <T as Missing>::Item) {}",
            "interface I { type Item; } fn f(x: I<Item = Missing>) {}",
        ] {
            let resolution = resolve(text);
            let names: Vec<_> = resolution
                .unresolved_symbols()
                .iter()
                .map(|symbol| symbol.name.as_str())
                .collect();
            assert_eq!(names, ["Missing"], "{text}");
        }
    }

    #[test]
    fn nested_projection_paths_require_qualification() {
        let resolution = resolve("interface I { type Item; } fn f<T: I>(x: T::Item::Other) {}");
        assert_eq!(resolution.sink().errors().len(), 1);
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
            resolution.unresolved_symbols().is_empty(),
            "expected impl symbols to resolve, got {:#?}",
            resolution.unresolved_symbols()
        );
    }
}
