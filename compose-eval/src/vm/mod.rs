//! Mutable evaluation state, calls, scopes, heap storage, and interface dispatch.

mod interfaces;
mod stack;

use crate::expression::eval_lambda;
use crate::vm::stack::{StackFrames, TrackMarker};
use compose_library::diag::{At, SourceDiagnostic, SourceResult, error};
use compose_library::engine::Engine;
use compose_library::foundations::args::Args;
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::scope::{
    Binding, BindingKind, Scopes, VariableAccessError, Visibility,
};
use compose_library::foundations::types::Func;
use compose_library::foundations::types::func::FuncKind;
use compose_library::gc::{Heap, Trace, UntypedRef};
use compose_library::sink::Sink;
use compose_library::world::SyntaxContext;
use compose_library::{Value, Vm, World};
use compose_syntax::ast::AstNode;
use compose_syntax::{Span, ast};
use compose_utils::{defer, trace_fn};
use ecow::EcoString;
pub use stack::Tracked;
pub use stack::TrackedContainer;
use std::fmt::Debug;
use std::ops::DerefMut;

/// Mutable runtime state for one Compose evaluation session.
///
/// A machine owns scopes, control flow, diagnostics, and its GC heap while
/// borrowing I/O, source, and library services from a [`World`].
pub struct Machine<'a> {
    pub(crate) checked_interfaces: interfaces::CheckedInterfaces,
    pub(crate) linked_symbols: std::collections::HashMap<Span, compose_resolve::SymbolId>,
    pub(crate) linked_values: std::collections::HashMap<compose_resolve::SymbolId, Value>,
    pub(crate) linked_names: std::collections::HashMap<Span, String>,
    pub(crate) linked_owners: std::collections::HashMap<Span, compose_resolve::SymbolId>,
    pub(crate) program_mode: bool,
    /// Checked coercion selected at each source span.
    pub coercions: std::collections::HashMap<Span, String>,
    /// Checked interface dispatch selected at each member-access span.
    pub interface_dispatch: std::collections::HashMap<Span, String>,
    /// Runtime interface specialization metadata keyed by interface name.
    pub interface_specs: std::collections::HashMap<String, Vec<String>>,
    /// Dynamically registered interface scopes and their concrete types.
    pub interface_witnesses: Vec<(
        String,
        compose_library::foundations::types::Type,
        compose_library::foundations::scope::Scope,
    )>,
    /// Active call frames and their lexical/flow scopes.
    pub frames: StackFrames<'a>,
    /// Pending non-local control-flow event.
    pub flow: Option<FlowEvent>,
    /// Borrowed world services and diagnostic sink.
    pub engine: Engine<'a>,
    /// Garbage-collected storage for runtime reference values.
    pub heap: Heap,
}

impl<'a> Vm<'a> for Machine<'a> {
    fn type_argument(
        &self,
        parameter: compose_typeinfo::TypeParameterId,
    ) -> Option<compose_typeinfo::semantic::DeclaredType> {
        self.frames.top.type_parameters.get(&parameter).cloned()
    }

    fn call_interface(
        &mut self,
        target: &compose_typeinfo::semantic::DeclaredType,
        interface: &compose_typeinfo::semantic::DeclaredType,
        mode: compose_typeinfo::EvidenceMode,
        name: &str,
        args: Args,
    ) -> SourceResult<Value> {
        let evidence = interfaces::Evidence {
            target: target.clone(),
            interface: interface.clone(),
            mode,
            implementation: None,
        };
        let value = self.selected_member(&evidence, name, args.span)?;
        let func = value.cast::<Func>().at(args.span)?;
        func.call(self, args)
    }
    fn coerce_interface(
        &mut self,
        value: Value,
        interface: &str,
        span: Span,
    ) -> SourceResult<Value> {
        if let Value::Interface(existing) = &value {
            if existing.ty.name() == interface {
                return Ok(value);
            }
            return Err(ecow::eco_vec![compose_library::diag::error!(
                span,
                "cross-interface coercion is not supported"
            )]);
        }
        let target = value.ty();
        let scope = if let Some((_, _, scope)) = self
            .interface_witnesses
            .iter()
            .rev()
            .find(|(i, t, _)| i == interface && t == &target)
        {
            scope.clone()
        } else if interface == "Display"
            && matches!(
                &value,
                Value::Int(_) | Value::Bool(_) | Value::Str(_) | Value::Unit(_) | Value::Vec(_)
            )
        {
            if let Value::Vec(vector) = &value {
                let values = vector.heap_ref().get_unwrap(&self.heap).to_vec();
                for value in values {
                    self.coerce_interface(value, "Display", span)?;
                }
            }
            let mut scope = compose_library::foundations::scope::Scope::new_lexical();
            use compose_library::foundations::scope::NativeScope;
            scope.bind(
                "display".into(),
                Value::scope()
                    .get("display")
                    .expect("native display method")
                    .clone(),
            );
            scope
        } else {
            return Err(ecow::eco_vec![compose_library::diag::error!(
                span,
                "{target} does not implement {interface}"
            )]);
        };
        let ty = compose_library::foundations::types::Type::class_with_scope(
            interface.into(),
            vec![],
            scope,
        );
        Ok(Value::Interface(Box::new(
            compose_library::foundations::value::InterfaceValue { value, ty },
        )))
    }
    fn heap(&self) -> &Heap {
        &self.heap
    }

    fn heap_mut(&mut self) -> &mut Heap {
        &mut self.heap
    }

    fn engine(&self) -> &Engine<'a> {
        &self.engine
    }

    fn engine_mut(&mut self) -> &mut Engine<'a> {
        &mut self.engine
    }

    fn call_func(&mut self, func: &Func, mut args: Args) -> SourceResult<Value> {
        args.validate()?;
        if let FuncKind::Native(native) = &func.kind {
            if let Some(signature) = native.signature() {
                let names = args
                    .items
                    .iter()
                    .map(|a| a.name.clone())
                    .collect::<Vec<_>>();
                let matched =
                    compose_typeinfo::semantic::match_arguments(&signature.parameters, &names)
                        .map_err(|message| {
                            ecow::eco_vec![compose_library::diag::error!(args.span, "{message}")]
                        })?;
                for (argument, index) in args.items.make_mut().iter_mut().zip(matched) {
                    if let compose_typeinfo::TypeExpr::App(interface, arguments) =
                        &signature.parameters[index].ty
                    {
                        if arguments.is_empty()
                            && self.interface_specs.contains_key(&interface.to_string())
                        {
                            argument.value.value = self.coerce_interface(
                                argument.value.value.clone(),
                                &interface.to_string(),
                                argument.value.span,
                            )?;
                        }
                    }
                }
            }
        }
        match &func.kind {
            FuncKind::Forwarding { interface, member } => {
                let Some(argument) = args.items.make_mut().first_mut() else {
                    compose_library::bail!(
                        args.span,
                        "dynamic interface member requires a receiver"
                    );
                };
                let Value::Interface(value) = &argument.value.value else {
                    compose_library::bail!(
                        argument.span,
                        "dynamic forwarding requires an interface value"
                    );
                };
                if value.ty.application() != Some(interface) {
                    compose_library::bail!(
                        argument.span,
                        "receiver does not package the selected applied interface"
                    );
                }
                let Some(binding) = value.ty.scope().get(member) else {
                    compose_library::bail!(
                        argument.span,
                        "member is unavailable on this interface value"
                    );
                };
                let callee = binding.read().clone().cast::<Func>().at(argument.span)?;
                argument.value.value = value.value.clone();
                callee.call(self, args)
            }
            FuncKind::Native(native) => self.with_frame(|vm| {
                vm.temp_root_scope(|vm| {
                    vm.frames.top.type_parameters = func.type_arguments.clone();
                    vm.track_tmp_root(func);
                    vm.track_tmp_root(&args);
                    native.call(vm, args)
                })
            }),
            FuncKind::Closure(closure) => eval_lambda(closure, self, args),
        }
    }
}

impl<'a> Machine<'a> {
    /// Creates a fresh evaluation session borrowing `world`.
    pub fn new(world: &'a dyn World) -> Self {
        Self {
            checked_interfaces: Default::default(),
            linked_symbols: Default::default(),
            linked_values: Default::default(),
            linked_names: Default::default(),
            linked_owners: Default::default(),
            program_mode: false,
            coercions: std::collections::HashMap::new(),
            interface_dispatch: std::collections::HashMap::new(),
            interface_specs: std::collections::HashMap::from([(
                "Display".into(),
                vec!["display".into()],
            )]),
            interface_witnesses: Vec::new(),
            frames: StackFrames::new(Some(world.library())),
            flow: None,
            engine: Engine {
                sink: Sink::default(),
                world,
            },
            heap: Heap::new(),
        }
    }

    /// Enter a new stack frame to evaluate `f`. This frame does not have access
    /// to any defined variables in other frames, but does share the same heap.
    /// This means references passed into this frame can share data.
    pub fn with_frame<T>(&mut self, f: impl FnOnce(&mut Machine) -> T) -> T {
        self.frames.enter();
        let result = f(self);
        self.frames.exit();
        result
    }

    /// Runs garbage collection when the heap's allocation policy requests it.
    ///
    /// Frames, linked values, checked evidence, and witnesses are all roots.
    pub fn maybe_gc(&mut self) {
        let roots = VmRoots {
            checked: &self.checked_interfaces,
            linked: &self.linked_values,
            witnesses: &self.interface_witnesses,
            frames: &self.frames,
            flow: &self.flow,
        };
        self.heap.maybe_gc(&roots);
    }

    /// Returns the diagnostic sink used by this evaluation session.
    pub fn sink_mut(&mut self) -> &mut Sink {
        &mut self.engine.sink
    }

    /// Executes `f` inside a new **lexical scope**.
    ///
    /// A lexical scope controls name bindings and shadowing. A fresh lexical
    /// scope is pushed before `f` is executed and is always popped afterwards,
    /// even if `f` introduces new bindings.
    ///
    /// # Scope behaviour
    /// - Always creates a new lexical scope
    /// - Scope is exited immediately after `f` returns
    pub fn in_lexical_scope<T>(&mut self, f: impl FnOnce(&mut Machine<'a>) -> T) -> T {
        trace_fn!("in_lexical_scope");
        self.frames.top.scopes.enter_lexical();
        let result = f(self);
        self.frames.top.scopes.exit_lexical();
        result
    }

    /// Executes `f` within a **flow scope**.
    ///
    /// A flow scope tracks temporary variables created within expressions.
    /// For example `x is Int y && y > 0` introduces a temporary variable `y`
    /// that is only valid within this expression.
    ///
    /// # Scope behaviour
    /// - Reuses the current flow scope if one exists
    /// - Otherwise creates a temporary flow scope
    /// - The flow scope is exited only if this function created it
    pub fn in_flow_scope<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let top_was_flow = self.scopes().top_flow().is_some();
        if !top_was_flow {
            self.scopes_mut().enter_flow();
        }

        let result = f(self);
        if !top_was_flow {
            self.scopes_mut().exit_flow();
        }

        result
    }

    /// Enters a **flow scope** and returns a guard that exits it when dropped.
    ///
    /// A flow scope tracks temporary variables created within expressions.
    /// For example `x is Int y && y > 0` introduces a temporary variable `y`
    /// that is only valid within this expression.
    ///
    /// If a flow scope is already active, it is reused and the guard becomes
    /// a no-op when dropped. Otherwise, a new flow scope is created and will be
    /// exited when the guard is dropped.
    ///
    /// This is the guard-based equivalent of [`Machine::in_flow_scope`], useful when
    /// control flow makes closure-based APIs inconvenient.
    ///
    /// # Drop behaviour
    /// - Scope exit is guaranteed when the guard is dropped
    /// - Safe to use with early returns or error propagation
    #[must_use]
    pub fn in_flow_scope_guard(&mut self) -> impl DerefMut<Target = Self> {
        let _trace_guard = compose_utils::TraceFnGuard::new("in_flow_scope_guard", None);
        let top_was_flow = self.scopes().top_flow().is_some();
        if !top_was_flow {
            self.scopes_mut().enter_flow();
        }

        defer(self, move |vm| {
            if !top_was_flow {
                vm.scopes_mut().exit_flow();
            }
            drop(_trace_guard);
        })
    }

    /// Enters a new **lexical scope** and returns a guard that exits it on drop.
    ///
    /// Lexical scopes control variable bindings and shadowing. This always
    /// creates a fresh lexical scope and guarantees that it is exited when
    /// the guard is dropped.
    ///
    /// This is the guard-based alternative to [`Machine::in_lexical_scope`].
    ///
    /// # Drop behaviour
    /// - Always exits the lexical scope on drop
    /// - Safe across early returns and error paths
    #[must_use]
    pub fn new_lexical_scope_guard(&mut self) -> impl DerefMut<Target = Self> {
        let _trace_guard = compose_utils::TraceFnGuard::new("lexical_scope_guard", None);
        self.scopes_mut().enter_lexical();
        defer(self, move |vm| {
            vm.scopes_mut().exit_lexical();
            drop(_trace_guard);
        })
    }

    /// Enters a **new flow scope**, unconditionally, and returns a guard.
    ///
    /// A flow scope tracks temporary variables created within expressions.
    /// For example `x is Int y && y > 0` introduces a temporary variable `y`
    /// that is only valid within this expression.
    ///
    /// Unlike [`Machine::in_flow_scope_guard`], this function always creates a fresh
    /// flow scope, even if one is already active. This is useful when a
    /// construct requires an isolated flow environment (e.g. match expressions).
    ///
    /// # Drop behaviour
    /// - Always exits the flow scope on drop
    /// - Caller location is tracked for debugging
    #[track_caller]
    #[must_use]
    pub fn new_flow_scope_guard(&mut self) -> impl DerefMut<Target = Self> {
        let _trace_guard = compose_utils::TraceFnGuard::new("new_flow_scope_guard", None);
        self.scopes_mut().enter_flow();
        defer(self, move |vm| {
            vm.scopes_mut().exit_flow();
            drop(_trace_guard);
        })
    }

    /// Returns the world supplying sources, I/O, and library registrations.
    pub fn world(&self) -> &dyn World {
        self.engine.world
    }

    /// Creates the library-facing syntax context for the current world and heap.
    pub fn syntax_ctx<'w>(&self) -> SyntaxContext<'w>
    where
        'a: 'w,
    {
        SyntaxContext {
            world: self.engine.world,
        }
    }

    /// Adds references reachable from `value` to the current frame's GC roots.
    pub fn track_tmp_root(&mut self, value: &impl Trace) {
        self.frames.top.track(value);
    }

    /// Prints current roots and their heap values through Rust's `dbg!` output.
    pub fn debug_tracked(&self, from: &str) {
        let mut tracked = Vec::new();
        self.frames
            .visit_refs(&mut |k| tracked.push((k, self.heap.get_untyped(k))));

        dbg!(from, &tracked);
    }

    /// Captures a checkpoint for the current frame's temporary roots.
    pub fn temp_root_marker(&mut self) -> TrackMarker {
        self.frames.top.marker()
    }

    /// Removes current-frame roots registered after `marker`.
    pub fn pop_temp_roots(&mut self, marker: TrackMarker) {
        self.frames.top.forget(marker);
    }

    /// Runs `f` and forgets every temporary root it registers before returning.
    ///
    /// Cleanup occurs for both `Ok` and `Err`, but not if `f` panics.
    pub fn temp_root_scope<T>(
        &mut self,
        f: impl FnOnce(&mut Machine<'a>) -> SourceResult<T>,
    ) -> SourceResult<T> {
        let marker = self.temp_root_marker();
        let result = f(self);
        self.pop_temp_roots(marker);
        result
    }

    /// Returns a guard that removes subsequently registered roots when dropped.
    pub fn temp_root_guard(&mut self) -> impl DerefMut<Target = Self> {
        let marker = self.temp_root_marker();
        // trace_log!("pushing temp roots: {:?}", marker);
        defer(self, move |vm| {
            // trace_log!("popping temp roots: {:?}", marker);
            vm.pop_temp_roots(marker)
        })
    }

    /// Defines a converted source binding in the current lexical scope.
    pub fn define(
        &mut self,
        var: ast::Ident,
        value: impl IntoValue,
        binding_kind: BindingKind,
        visibility: Visibility,
    ) -> SourceResult<&mut Binding> {
        self.try_bind(
            var.get().clone(),
            Binding::new(value, var.span())
                .with_kind(binding_kind)
                .with_visibility(visibility),
        )
    }

    /// Inserts `binding` into the current scope, diagnosing name conflicts.
    pub fn try_bind(&mut self, name: EcoString, binding: Binding) -> SourceResult<&mut Binding> {
        let span = binding.span();
        self.scopes_mut()
            .top_lexical_mut()
            .try_bind(name, binding)
            .at(span)
    }

    /// Inserts through the scope's unchecked binding contract.
    pub fn bind(&mut self, name: EcoString, binding: Binding) -> &mut Binding {
        self.scopes_mut().top_lexical_mut().bind(name, binding)
    }

    pub(crate) fn scopes(&self) -> &Scopes<'a> {
        &self.frames.top.scopes
    }
    pub(crate) fn scopes_mut(&mut self) -> &mut Scopes<'a> {
        &mut self.frames.top.scopes
    }

    /// Looks up a binding visible in the current frame.
    pub fn get(&self, name: &str) -> Result<&Binding, VariableAccessError> {
        self.scopes().get(name)
    }

    pub(crate) fn linked_value(&self, span: Span) -> Option<Value> {
        if !self.program_mode {
            return None;
        }
        self.linked_symbols
            .get(&span)
            .and_then(|id| self.linked_values.get(id))
            .cloned()
    }

    pub(crate) fn linked_owner(&self, span: Span) -> Option<Value> {
        if !self.program_mode {
            return None;
        }
        self.linked_owners
            .get(&span)
            .and_then(|id| self.linked_values.get(id))
            .cloned()
    }

    /// Mutably looks up a binding visible in the current frame.
    pub fn get_mut(&mut self, name: &str) -> Result<&mut Binding, VariableAccessError> {
        self.scopes_mut().get_mut(name)
    }
}

impl Debug for Machine<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Vm")
            .field("frames", &self.frames)
            .field("flow", &self.flow)
            .field("sink", &self.engine)
            .field("heap", &self.heap)
            .finish()
    }
}

#[derive(Debug, Clone)]
/// Non-local control flow awaiting handling by an enclosing construct.
pub enum FlowEvent {
    /// Continue the nearest loop; contains the originating span.
    Continue(Span),
    /// Break the nearest loop with an optional value.
    Break(Span, Option<Value>),
    /// Return from the current callable with an optional value.
    Return(Span, Option<Value>),
}

impl Trace for FlowEvent {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        match self {
            FlowEvent::Continue(_) => {}
            FlowEvent::Break(_, Some(value)) => value.visit_refs(f),
            FlowEvent::Break(_, None) => {}
            FlowEvent::Return(_, Some(value)) => value.visit_refs(f),
            FlowEvent::Return(_, None) => {}
        }
    }
}

impl FlowEvent {
    pub(crate) fn forbidden(&self) -> SourceDiagnostic {
        match *self {
            Self::Break(span, _) => {
                error!(span, "cannot break outside of a loop")
            }
            Self::Return(span, _) => {
                error!(span, "cannot return outside of a function")
            }
            Self::Continue(span) => {
                error!(span, "cannot continue outside of a loop")
            }
        }
    }
}

#[derive(Debug)]
/// Aggregate heap roots held outside ordinary lexical bindings.
pub struct VmRoots<'a> {
    pub(crate) checked: &'a interfaces::CheckedInterfaces,
    /// Values linked to program symbols.
    pub linked: &'a std::collections::HashMap<compose_resolve::SymbolId, Value>,
    /// Runtime scopes retained as interface witnesses.
    pub witnesses: &'a [(
        String,
        compose_library::foundations::types::Type,
        compose_library::foundations::scope::Scope,
    )],
    /// Active and suspended call frames.
    pub frames: &'a StackFrames<'a>,
    /// Value carried by pending non-local control flow, when any.
    pub flow: &'a Option<FlowEvent>,
}

impl Trace for VmRoots<'_> {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for scope in self
            .checked
            .scopes
            .values()
            .chain(self.checked.defaults.values())
        {
            scope.visit_refs(f);
        }
        for ty in self.checked.type_values.values() {
            ty.visit_refs(f);
        }
        for value in self.linked.values() {
            value.visit_refs(f);
        }
        self.frames.visit_refs(f);
        for (_, _, scope) in self.witnesses {
            scope.visit_refs(f);
        }
        if let Some(flow) = self.flow {
            flow.visit_refs(f);
        }
    }
}

impl Machine<'_> {}
