//! First-class native and source callable values.
//!
//! [`Func`] retains its callable kind, source span, and applied type arguments.
//! Invoke it through [`Func::call`] with validated
//! [`Args`] and the active VM.

use crate::diag::{SourceResult, StrResult, bail};
use crate::foundations::args::Args;
use crate::vm::Vm;
use compose_library::Value;
use compose_library::diag::Spanned;
use compose_library::foundations::scope::Scope;
use compose_library::gc::{Trace, UntypedRef};
use compose_library::sink::Sink;
use compose_macros::{cast, ty};
use compose_syntax::ast::AstNode;
use compose_syntax::{Span, SyntaxNode, ast};
use compose_utils::Static;
use ecow::EcoString;
use std::fmt;
use std::sync::LazyLock;

#[derive(Clone, Debug, PartialEq)]
#[ty(cast)]
pub struct Func {
    pub type_arguments: std::collections::BTreeMap<
        compose_typeinfo::TypeParameterId,
        compose_typeinfo::semantic::DeclaredType,
    >,
    pub kind: FuncKind,
    pub span: Span,
}

impl Func {
    pub(crate) fn spanned(mut self, span: Span) -> Func {
        if self.span.is_detached() {
            self.span = span;
        }
        self
    }

    pub(crate) fn named(mut self, name: Spanned<EcoString>) -> Func {
        if let FuncKind::Closure(closure) = &mut self.kind {
            closure.name = Some(name);
        }
        self
    }

    pub(crate) fn span(&self) -> Span {
        self.span
    }
}

impl fmt::Display for Func {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            FuncKind::Native(native) => write!(f, "{}", native.0.name),
            FuncKind::Closure(closure) => closure.fmt(f),
            FuncKind::Forwarding { member, .. } => write!(f, "{member}"),
        }
    }
}

impl Trace for Func {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        match &self.kind {
            FuncKind::Native(native) => {
                native.scope.visit_refs(f);
            }
            FuncKind::Closure(closure) => {
                closure.captured.visit_refs(f);
            }
            FuncKind::Forwarding { .. } => {}
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum FuncKind {
    /// A qualified dynamic member obtains its witness from its first argument.
    Forwarding {
        interface: compose_typeinfo::semantic::DeclaredType,
        member: String,
    },
    Native(Static<NativeFuncData>),
    Closure(Box<Closure>),
}

impl Func {
    pub fn call(&self, vm: &mut dyn Vm, args: Args) -> SourceResult<Value> {
        vm.call_func(self, args)
    }

    pub fn scope(&self) -> Option<&'static Scope> {
        match &self.kind {
            FuncKind::Native(native) => Some(&native.0.scope),
            FuncKind::Closure(_) => None,
            FuncKind::Forwarding { .. } => None,
        }
    }

    pub fn name(&self) -> Option<&str> {
        match &self.kind {
            FuncKind::Native(native) => Some(native.0.name),
            FuncKind::Closure(closure) => closure.name.as_ref().map(|name| name.value.as_str()),
            FuncKind::Forwarding { member, .. } => Some(member),
        }
    }

    pub fn field(&self, field: &str, access_span: Span, sink: &mut Sink) -> StrResult<&Value> {
        let scope = self
            .scope()
            .ok_or("Cannot access fields on user-defined functions")?;
        match scope.get(field) {
            Some(binding) => Ok(binding.read_checked(access_span, sink)),
            None => match self.name() {
                Some(name) => bail!("function `{name}` does not contain field `{field}`"),
                None => bail!("Function does not contain field `{field}`"),
            },
        }
    }

    pub fn path(&self, path: &str, access_span: Span, sink: &mut Sink) -> StrResult<&Value> {
        let scope = self
            .scope()
            .ok_or("Cannot access fields on user-defined functions")?;
        match scope.get(path) {
            Some(binding) => Ok(binding.read_checked(access_span, sink)),
            None => match self.name() {
                Some(name) => bail!("function `{name}` does not contain associated field `{path}`"),
                None => bail!("Function does not contain associated field `{path}`"),
            },
        }
    }

    pub fn is_associated_function(&self) -> bool {
        match &self.kind {
            FuncKind::Native(n) => match n.fn_type {
                FuncType::Method => false,
                FuncType::MethodMut => false,
                FuncType::Associated => true,
            },
            FuncKind::Closure(closure) => closure.func_type == FuncType::Associated,
            FuncKind::Forwarding { .. } => false,
        }
    }
}

pub trait NativeFunc {
    fn data() -> &'static NativeFuncData;
}

/// Native execution entry point and its optional checked contract.
#[derive(Debug)]
pub struct NativeFuncData {
    /// Runtime adapter responsible for argument extraction and result conversion.
    pub closure: fn(&mut dyn Vm, &mut Args) -> SourceResult<Value>,
    /// Source-visible callable name.
    pub name: &'static str,
    /// Associated runtime members initialized on first access.
    pub scope: LazyLock<&'static Scope>,
    /// Receiver access required by runtime invocation.
    pub fn_type: FuncType,
    /// Checked contract; `None` explicitly marks a runtime-only callable.
    pub signature: LazyLock<Option<compose_typeinfo::CallableSignature>>,
}

impl NativeFuncData {
    pub fn call(&self, vm: &mut dyn Vm, mut args: Args) -> SourceResult<Value> {
        (self.closure)(vm, &mut args)
    }

    /// Borrow checked metadata, or `None` for a runtime-only callable.
    pub fn signature(&self) -> Option<&compose_typeinfo::CallableSignature> {
        self.signature.as_ref()
    }
}

#[derive(Debug, Clone)]
pub struct Closure {
    /// Checked generic substitutions captured when selecting this callable.
    pub type_arguments: std::collections::BTreeMap<
        compose_typeinfo::TypeParameterId,
        compose_typeinfo::semantic::DeclaredType,
    >,
    pub node: SyntaxNode,
    /// Hoisted sibling function declarations, recreated without capturing runtime locals.
    pub declarations: Vec<SyntaxNode>,
    pub num_pos_params: usize,
    /// Source-visible callable name.
    pub name: Option<Spanned<EcoString>>,
    pub captured: Scope,
    /// Whether this source function receives an implicit dot-call receiver.
    pub func_type: FuncType,
    /// Source class name made available as `Self` while invoking a method.
    pub owner: Option<EcoString>,
}

impl PartialEq for Closure {
    fn eq(&self, other: &Self) -> bool {
        self.node == other.node
    }
}

impl fmt::Display for Closure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let params = if let Some(closure) = self.node.cast::<ast::Lambda>() {
            closure.params()
        } else {
            self.node
                .cast::<ast::FnItem>()
                .expect("closure or function item")
                .params()
        }
        .to_untyped()
        .to_text();

        write!(f, "{} => ...", params)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FuncType {
    Method,
    MethodMut,
    Associated,
}

impl From<FuncKind> for Func {
    fn from(value: FuncKind) -> Self {
        Self {
            type_arguments: Default::default(),
            span: Span::detached(),
            kind: value,
        }
    }
}

impl From<&'static NativeFuncData> for Func {
    fn from(data: &'static NativeFuncData) -> Self {
        FuncKind::Native(Static(data)).into()
    }
}

impl From<Closure> for Func {
    fn from(closure: Closure) -> Self {
        FuncKind::Closure(Box::new(closure)).into()
    }
}

#[derive(Debug)]
pub struct ParamInfo {
    /// Source-visible callable name.
    pub name: &'static str,
}

cast! {
    &'static NativeFuncData,
    self => Func::from(self).into_value(),
}
