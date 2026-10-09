//! Runtime bindings, lexical scopes, and flow scopes.
//!
//! [`Scopes`] manages the active scope stack during evaluation. Use lexical
//! scopes for bindings that follow block lifetime and flow scopes for temporary
//! pattern/condition bindings. [`Scope`] also forms the namespace published by
//! native modules and types.

use crate::diag::{At, IntoSourceDiagnostic, SourceDiagnostic, SourceResult, error, warning};
use compose_error_codes::{
    E0004_MUTATE_IMMUTABLE_VARIABLE, E0011_UNBOUND_VARIABLE, W0001_USED_UNINITIALIZED_VARIABLE,
};
use compose_library::diag::{StrResult, bail};
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::types::NativeType;
use compose_library::foundations::types::{Func, Type, func::NativeFunc, func::NativeFuncData};
use compose_library::gc::{Trace, UntypedRef};
use compose_library::sink::Sink;
use compose_library::{Library, Value};
use compose_syntax::{Label, Span};
use compose_utils::trace_log;
use ecow::{EcoString, eco_format, eco_vec};
use indexmap::IndexMap;
use indexmap::map::Entry;
use std::collections::HashSet;
use std::fmt::Debug;
use std::hash::Hash;
use std::sync::LazyLock;
use strsim::jaro_winkler;
use tap::Pipe;

pub trait NativeScope {
    fn scope() -> &'static Scope;
}

pub static EMPTY_SCOPE: LazyLock<Scope> = LazyLock::new(Scope::new_lexical);

/// Active runtime scopes with an optional standard-library namespace.
///
/// Lexical and flow scopes share one stack. The bottom lexical scope is always
/// retained; flow scopes may temporarily sit above the active lexical scope.
#[derive(Clone)]
pub struct Scopes<'a> {
    stack: Vec<Scope>,
    lib: Option<&'a Library>,
}

impl<'a> Scopes<'a> {
    pub fn new(lib: Option<&'a Library>) -> Self {
        Self {
            stack: vec![Scope::new_lexical()],
            lib,
        }
    }

    pub fn top_lexical(&self) -> &Scope {
        &self.stack[self.top_lexical_index()]
    }

    pub fn top_lexical_mut(&mut self) -> &mut Scope {
        let index = self.top_lexical_index();
        &mut self.stack[index]
    }

    pub fn top_flow(&self) -> Option<&Scope> {
        match self.stack.last() {
            Some(s) if s.kind() == ScopeKind::Flow => Some(s),
            _ => None,
        }
    }

    pub fn top_flow_mut(&mut self) -> Option<&mut Scope> {
        match self.stack.last_mut() {
            Some(s) if s.kind() == ScopeKind::Flow => Some(s),
            _ => None,
        }
    }

    pub fn clear_top_lexical(&mut self) {
        let index = self.top_lexical_index();
        self.stack.truncate(index + 1);
        self.stack[index].map.clear();
    }

    pub fn enter_lexical(&mut self) {
        self.stack.push(Scope::new_lexical());
        trace_log!("entered_lexical");
    }

    #[track_caller]
    pub fn exit_lexical(&mut self) {
        let index = self.top_lexical_index();
        assert!(index != 0, "cannot exit the bottom lexical scope");
        self.stack.truncate(index);
        trace_log!("exited_lexical");
    }

    pub fn enter_flow(&mut self) {
        self.stack.push(Scope::new_flow());
    }

    #[track_caller]
    pub fn exit_flow(&mut self) -> Scope {
        assert_eq!(
            self.stack.last().map(Scope::kind),
            Some(ScopeKind::Flow),
            "cannot exit a flow scope when none is active"
        );
        self.stack.pop().expect("active flow scope")
    }

    pub fn get(&self, name: &str) -> Result<&Binding, VariableAccessError> {
        self.stack
            .iter()
            .rev()
            .chain(self.lib.iter().map(|lib| lib.global.scope()))
            .find_map(|scope| scope.get(name))
            .ok_or_else(|| self.unbound_error(name.into()))
    }

    pub fn get_mut(&mut self, name: &str) -> Result<&mut Binding, VariableAccessError> {
        // Resolve first so error construction does not overlap the mutable search.
        let _ = self.get(name)?;

        self.stack
            .iter_mut()
            .rev()
            .find_map(|scope| scope.get_mut(name))
            .ok_or_else(
                || match self.lib.and_then(|base| base.global.scope().get(name)) {
                    Some(_) => VariableAccessError::MutateConstant(name.into()),
                    None => {
                        debug_assert!(false, "the immutable lookup already validated this name");
                        VariableAccessError::Unbound(UnboundError {
                            name: name.into(),
                            item: UnboundItem::Variable,
                            possible_misspellings: Vec::new(),
                        })
                    }
                },
            )
    }

    fn unbound_error(&self, name: EcoString) -> VariableAccessError {
        let all_idents = self
            .stack
            .iter()
            .chain(self.lib.iter().map(|lib| lib.global.scope()))
            .flat_map(|scope| scope.map.keys());

        VariableAccessError::Unbound(UnboundError {
            possible_misspellings: similar_idents(&name, all_idents),
            item: UnboundItem::Variable,
            name,
        })
    }

    fn top_lexical_index(&self) -> usize {
        self.stack
            .iter()
            .rposition(|scope| scope.kind() == ScopeKind::Lexical)
            .expect("scope stack always contains a lexical scope")
    }
}

impl Default for Scopes<'_> {
    fn default() -> Self {
        Self::new(None)
    }
}

impl Debug for Scopes<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Scopes")
            .field("stack", &self.stack)
            .finish()
    }
}

#[derive(Debug, Clone)]
pub enum VariableAccessError {
    Unbound(UnboundError),
    /// Attempted to mutate a constant. Contains the name of the constant that was attempted to mutate.
    MutateConstant(EcoString),
}

impl IntoSourceDiagnostic for VariableAccessError {
    fn into_source_diagnostic(self, span: Span) -> SourceDiagnostic {
        match self {
            VariableAccessError::Unbound(err) => err.to_diag(span),
            VariableAccessError::MutateConstant(name) => error!(
                span, "cannot mutate constant `{name}`";
                label_message: "is a constant from the standard library";
                hint: "constants can be shadowed, but not mutated";
            ),
        }
    }
}

#[derive(Debug, Clone)]
pub struct UnboundError {
    pub name: EcoString,
    pub item: UnboundItem,
    pub possible_misspellings: Vec<EcoString>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum UnboundItem {
    Variable,
    /// A field or method (optionally with the name of the type)
    FieldOrMethod(Option<EcoString>),
    AssociatedFieldOrFunction(EcoString),
}

impl UnboundError {
    pub fn with_item(self, item: UnboundItem) -> Self {
        Self { item, ..self }
    }
    pub fn to_diag(self, span: Span) -> SourceDiagnostic {
        let mut diag = match &self.item {
            UnboundItem::Variable => error!(
                span, "unbound variable `{}`", self.name;
                label_message: "this variable is unbound here";
                code: &E0011_UNBOUND_VARIABLE
            ),
            UnboundItem::FieldOrMethod(Some(ty)) => error!(
                span, "type `{ty}` has no field or method named `{}`", self.name;
                label_message: "this field or method does not exist on type `{ty}`";
            ),
            UnboundItem::FieldOrMethod(_) => error!(
                span, "unbound field or method `{}`", self.name;
                label_message: "this field or method is unbound here";
            ),
            UnboundItem::AssociatedFieldOrFunction(assoc) => error!(
                span, "no associated function or field named `{}` found for type `{}`", self.name, assoc;
                label_message: "this field or method is unbound here";
            ),
        };

        if let Some(hint) = self.misspellings_hint_message() {
            diag.hint(hint);
        }
        diag
    }

    pub fn misspellings_hint_message(&self) -> Option<EcoString> {
        if self.possible_misspellings.is_empty() {
            return None;
        }

        Some(eco_format!(
            "did you mean one of these?\n{}",
            self.possible_misspellings
                .iter()
                .map(|i| eco_format!("  - `{i}`"))
                .collect::<Vec<_>>()
                .join("\n"),
        ))
    }
}

impl<T> At<T> for Result<T, UnboundError> {
    fn at(self, span: Span) -> SourceResult<T> {
        self.map_err(|err| eco_vec!(err.to_diag(span)))
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ScopeKind {
    /// A flow scope tracks temporary variables created within expressions.
    /// For example, `x is Int y && y > 0` introduces a temporary variable `y`
    /// that is only valid within this expression.
    Flow,
    #[default]
    Lexical,
}

/// Stores bindings within one runtime scope.
#[derive(Debug, Default, Clone)]
pub struct Scope {
    kind: ScopeKind,
    map: IndexMap<EcoString, Binding>,
}

impl Trace for Scopes<'_> {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for scope in self.stack.iter() {
            scope.visit_refs(f);
        }
    }
}

impl Trace for Scope {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for v in self.map.values() {
            v.value.visit_refs(f);
        }
    }
}

impl Scope {
    pub fn try_bind(&mut self, name: EcoString, binding: Binding) -> StrResult<&mut Binding> {
        Ok(match self.map.entry(name) {
            Entry::Occupied(mut entry) => {
                if entry.get().kind == BindingKind::Constant {
                    bail!("cannot redefine a constant in the same scope");
                }
                entry.insert(binding);
                entry.into_mut()
            }
            Entry::Vacant(entry) => entry.insert(binding),
        })
    }

    pub fn bind(&mut self, name: EcoString, binding: Binding) -> &mut Binding {
        match self.map.entry(name) {
            Entry::Occupied(mut entry) => {
                entry.insert(binding);
                entry.into_mut()
            }
            Entry::Vacant(entry) => entry.insert(binding),
        }
    }

    pub fn define_func<T: NativeFunc>(&mut self) -> &mut Binding {
        let data = T::data();
        self.define(data.name, Func::from(data))
    }

    pub fn define_func_with_data(&mut self, data: &'static NativeFuncData) {
        self.define(data.name, Func::from(data));
    }

    /// Define a variable as a constant value. It cannot be overwritten.
    pub fn define(&mut self, name: &'static str, value: impl IntoValue) -> &mut Binding {
        let binding = Binding::new(value, Span::detached())
            .with_kind(BindingKind::Constant)
            .with_visibility(Visibility::Public);
        self.bind(name.into(), binding)
    }

    pub fn define_type<T: NativeType>(&mut self) -> &mut Binding {
        let data = T::data();
        self.define(data.name, Type::from(data))
    }

    pub fn bindings(&self) -> &IndexMap<EcoString, Binding> {
        &self.map
    }

    pub fn kind(&self) -> ScopeKind {
        self.kind
    }
}

impl Scope {
    pub fn new_lexical() -> Self {
        Default::default()
    }

    /// A flow scope tracks temporary variables created within expressions.
    /// For example, `x is Int y && y > 0` introduces a temporary variable `y`
    /// that is only valid within this expression.
    pub fn new_flow() -> Self {
        Self {
            kind: ScopeKind::Flow,
            ..Default::default()
        }
    }

    pub fn get(&self, name: &str) -> Option<&Binding> {
        self.map.get(name)
    }

    pub fn get_mut(&mut self, name: &str) -> Option<&mut Binding> {
        self.map.get_mut(name)
    }

    pub fn try_get(&self, name: &str) -> Result<&Binding, UnboundError> {
        self.map.get(name).ok_or_else(|| UnboundError {
            name: name.into(),
            item: UnboundItem::Variable,
            possible_misspellings: self.get_similar_bindings(name),
        })
    }

    pub fn get_similar_bindings(&self, name: &str) -> Vec<EcoString> {
        similar_idents(name, self.map.keys())
    }
}

fn similar_idents(name: &str, idents: impl IntoIterator<Item = impl AsRef<str>>) -> Vec<EcoString> {
    let mut similar_idents: Vec<_> = idents
        .into_iter()
        .filter_map(|ident| {
            let ident = ident.as_ref();
            let score = jaro_winkler(name, ident);
            (score > 0.8).then_some((EcoString::from(ident), score))
        })
        .collect();
    similar_idents.sort_unstable_by(|a, b| b.1.total_cmp(&a.1));

    let mut seen = HashSet::new();

    similar_idents
        .into_iter()
        .filter_map(|(ident, _)| {
            if seen.insert(ident.clone()) {
                Some(ident)
            } else {
                None
            }
        })
        .collect()
}

#[derive(Debug, Clone)]
pub struct Binding {
    value: Value,
    span: Span,
    kind: BindingKind,
    visibility: Visibility,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BindingKind {
    Immutable { first_assign: Option<Span> },
    Mutable,
    Uninitialized,
    UninitializedMutable,
    Constant,
    Param,
    ParamMut,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Visibility {
    Public,
    Private,
}

impl BindingKind {
    pub fn is_mut(&self) -> bool {
        matches!(
            self,
            BindingKind::Mutable | BindingKind::ParamMut | BindingKind::UninitializedMutable
        )
    }
}

impl Binding {
    pub fn new(value: impl IntoValue, span: Span) -> Self {
        Self {
            kind: BindingKind::Immutable { first_assign: None },
            value: value.into_value(),
            visibility: Visibility::Private,
            span,
        }
    }

    pub fn with_kind(self, kind: BindingKind) -> Self {
        Self { kind, ..self }
    }

    pub fn with_visibility(self, visibility: Visibility) -> Self {
        Self { visibility, ..self }
    }

    pub fn detached(value: impl IntoValue) -> Self {
        Self::new(value, Span::detached())
    }

    pub fn read(&self) -> &Value {
        &self.value
    }

    /// Read the value behind the binding.
    ///
    /// A warning is emitted to the sink if the variable was not yet initialized.
    pub fn read_checked(&self, access_span: Span, sink: &mut Sink) -> &Value {
        if self.is_uninitialized() {
            sink.warn(
                warning!(access_span, "use of variable before it has been initialized";)
                    .with_code(&W0001_USED_UNINITIALIZED_VARIABLE)
                    .with_label_message("use of uninitialized variable")
                    .with_label(Label::secondary(
                        self.span,
                        "variable declared here without an initial value",
                    ))
                    .with_note("uninitialised variables evaluate to `()` by default"),
            )
        }
        self.read()
    }

    /// Get a mutable reference to the value behind the binding
    ///
    /// Returns an error if the value is not mutable.
    ///
    /// If the binding was not yet initialized, its kind will be updated to the corresponding
    /// initialized kind.
    pub fn write(&mut self, access_span: Span) -> SourceResult<&mut Value> {
        match self.kind {
            BindingKind::ParamMut | BindingKind::Mutable => Ok(&mut self.value),
            BindingKind::Immutable { first_assign } => Err(eco_vec![
                error!(
                    access_span,
                    "cannot reassign to a variable declared as immutable"
                )
                .with_code(&E0004_MUTATE_IMMUTABLE_VARIABLE)
                .with_label(Label::secondary(self.span, "was defined as immutable here"))
                .pipe(|diag| {
                    if let Some(first_assign) = first_assign {
                        diag.with_label(Label::secondary(
                            first_assign,
                            "first assignment occurred here",
                        ))
                        .with_label_message("cannot reassign an immutable variable")
                    } else {
                        diag.with_label_message("is immutable")
                    }
                })
                .with_note("variables are immutable by default")
                .with_hint("make the variable mutable by writing `let mut`")
            ]),
            BindingKind::Param => Err(eco_vec![
                error!(access_span, "cannot assign to an immutable parameter")
                    .with_label_message("is an immutable parameter")
                    .with_label(Label::secondary(
                        self.span,
                        "this parameter is immutable, add `mut` to make it mutable"
                    ))
            ]),
            BindingKind::Constant => Err(eco_vec![
                error!(access_span, "cannot assign to a constant variable")
                    .with_label_message("is constant")
                    .with_label(Label::secondary(self.span, "was defined as constant here"))
            ]),
            BindingKind::Uninitialized => {
                self.kind = BindingKind::Immutable {
                    first_assign: Some(access_span),
                };
                Ok(&mut self.value)
            }
            BindingKind::UninitializedMutable => {
                self.kind = BindingKind::Mutable;
                Ok(&mut self.value)
            }
        }
    }

    pub fn is_uninitialized(&self) -> bool {
        matches!(
            self.kind,
            BindingKind::Uninitialized | BindingKind::UninitializedMutable
        )
    }

    pub fn span(&self) -> Span {
        self.span
    }

    pub fn kind(&self) -> BindingKind {
        self.kind
    }

    pub fn visibility(&self) -> Visibility {
        self.visibility
    }

    pub fn is_mutable(&self) -> bool {
        self.kind.is_mut()
    }
}

#[cfg(test)]
mod tests {
    use super::{ScopeKind, Scopes};

    #[test]
    fn failed_scope_exits_preserve_the_bottom_lexical_scope() {
        let mut scopes = Scopes::default();

        let lexical = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            scopes.exit_lexical();
        }));
        assert!(lexical.is_err());
        assert_eq!(scopes.stack.len(), 1);
        assert_eq!(scopes.stack[0].kind(), ScopeKind::Lexical);

        let flow = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            scopes.exit_flow();
        }));
        assert!(flow.is_err());
        assert_eq!(scopes.stack.len(), 1);
        assert_eq!(scopes.stack[0].kind(), ScopeKind::Lexical);
    }
}
