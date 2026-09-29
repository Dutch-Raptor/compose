//! Shared type structure. The phase parameters keep live inference out of declarations and results.
use crate::{SymbolId, TypeName};
use std::fmt;

/// A type tree shared by declarations, inference, and checked results.
/// `V` and `E` select the variable and recovery payloads allowed in each phase.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeExpr<V, E> {
    /// The core integer type.
    Int,
    /// The core branching type.
    Bool,
    /// The core string type.
    Str,
    /// The value of normally completing statements and loops.
    Unit,
    /// A nominal definition applied to arguments in declaration order.
    App(TypeName, Vec<Self>),
    /// A structural function type: positional parameters and result.
    Fn(Vec<FunctionParameter<Self>>, Box<Self>),
    /// A rigid generic binder, distinct from an inference variable.
    Param(SymbolId),
    /// An unavailable type carrying phase-specific recovery information.
    Unknown(E),
    /// A live inference variable; unavailable in declarations and final results.
    Var(V),
}

/// One positional function parameter, including the access it requires.
#[derive(Debug, Clone)]
pub struct FunctionParameter<T> {
    /// Optional source name, used to explain callable contracts.
    pub name: Option<String>,
    /// Whether callers must supply a mutable place for this argument.
    pub mutable: bool,
    /// The value type accepted by this parameter.
    pub ty: T,
}

impl<T: PartialEq> PartialEq for FunctionParameter<T> {
    fn eq(&self, other: &Self) -> bool {
        self.mutable == other.mutable && self.ty == other.ty
    }
}

impl<T: Eq> Eq for FunctionParameter<T> {}

impl<T> FunctionParameter<T> {
    /// Create a positional parameter with an optional source name and access mode.
    pub const fn new(name: Option<String>, mutable: bool, ty: T) -> Self {
        Self { name, mutable, ty }
    }

    /// Create an unnamed shared parameter.
    pub const fn positional(ty: T) -> Self {
        Self::new(None, false, ty)
    }
}

/// Recovery information retained when a type cannot be determined.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unknown<V, C> {
    /// The generic binder that introduced this hole, when known.
    pub parameter: Option<SymbolId>,
    /// The inference identity shared by occurrences of this hole.
    pub variable: V,
    /// Diagnostic causes retained for deduplication and presentation.
    pub causes: Vec<C>,
}

impl<V, C> Unknown<V, C> {
    /// Borrow the original diagnostic causes without reordering them.
    pub fn causes(&self) -> &[C] {
        &self.causes
    }
}

/// One step through a type tree, used to locate diagnostic holes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum TypePath {
    /// A nominal type argument by declaration order.
    Argument(usize),
    /// A function parameter by call order.
    Parameter(usize),
    /// The result of a function type.
    Return,
}

/// A name lookup supplied by a consumer, without a dependency on its resolver.
pub trait SymbolNames {
    /// Look up a display spelling; missing names fall back to the symbol identity.
    fn symbol_name(&self, id: SymbolId) -> Option<&str>;
}

impl<V, E> TypeExpr<V, E> {
    /// Convert phase payloads while preserving nominal identities and tree shape.
    pub fn map_leaves<W, F>(
        &self,
        variable: &mut impl FnMut(&V) -> W,
        error: &mut impl FnMut(&E) -> F,
    ) -> TypeExpr<W, F> {
        match self {
            Self::Int => TypeExpr::Int,
            Self::Bool => TypeExpr::Bool,
            Self::Str => TypeExpr::Str,
            Self::Unit => TypeExpr::Unit,
            Self::Param(id) => TypeExpr::Param(*id),
            Self::Var(v) => TypeExpr::Var(variable(v)),
            Self::Unknown(e) => TypeExpr::Unknown(error(e)),
            Self::App(name, args) => TypeExpr::App(
                name.clone(),
                args.iter().map(|t| t.map_leaves(variable, error)).collect(),
            ),
            Self::Fn(args, ret) => TypeExpr::Fn(
                args.iter()
                    .map(|parameter| {
                        FunctionParameter::new(
                            parameter.name.clone(),
                            parameter.mutable,
                            parameter.ty.map_leaves(variable, error),
                        )
                    })
                    .collect(),
                Box::new(ret.map_leaves(variable, error)),
            ),
        }
    }

    /// Build a nominal application; callers are responsible for checking arity.
    pub fn app(name: TypeName, arguments: Vec<Self>) -> Self {
        Self::App(name, arguments)
    }

    /// Build a structural callable type.
    pub fn function(parameters: Vec<Self>, result: Self) -> Self {
        Self::Fn(
            parameters
                .into_iter()
                .map(FunctionParameter::positional)
                .collect(),
            Box::new(result),
        )
    }

    /// Build a structural callable type with parameter names and access modes.
    pub fn function_with_parameters(
        parameters: Vec<FunctionParameter<Self>>,
        result: Self,
    ) -> Self {
        Self::Fn(parameters, Box::new(result))
    }

    /// Follow a diagnostic path, returning `None` if its shape no longer matches.
    pub fn at_path(&self, path: &[TypePath]) -> Option<&Self> {
        path.iter().try_fold(self, |ty, step| match (ty, step) {
            (Self::App(_, args), TypePath::Argument(i)) => args.get(*i),
            (Self::Fn(args, _), TypePath::Parameter(i)) => args.get(*i).map(|p| &p.ty),
            (Self::Fn(_, result), TypePath::Return) => Some(result.as_ref()),
            _ => None,
        })
    }

    /// Format generic binders using consumer-owned display names.
    pub fn display_with_symbols<'a, N: SymbolNames>(
        &'a self,
        symbols: Option<&'a N>,
    ) -> impl fmt::Display + 'a {
        TypeDisplay {
            ty: self,
            symbols: symbols.map(|s| s as &dyn SymbolNames),
            hole: None,
        }
    }

    /// Format selected recovery leaves as `{unknown}` for diagnostic snippets.
    pub fn display_with_hole<'a, N: SymbolNames>(
        &'a self,
        symbols: Option<&'a N>,
        hole: &'a dyn Fn(&E) -> bool,
    ) -> impl fmt::Display + 'a {
        TypeDisplay {
            ty: self,
            symbols: symbols.map(|s| s as &dyn SymbolNames),
            hole: Some(hole),
        }
    }

    /// Collect matching recovery paths in argument and parameter order.
    pub fn unknown_paths(&self, predicate: impl Fn(&E) -> bool) -> Vec<Vec<TypePath>> {
        fn walk<V, E>(
            ty: &TypeExpr<V, E>,
            test: &impl Fn(&E) -> bool,
            path: &mut Vec<TypePath>,
            out: &mut Vec<Vec<TypePath>>,
        ) {
            match ty {
                TypeExpr::Unknown(e) if test(e) => out.push(path.clone()),
                TypeExpr::App(_, args) => {
                    for (i, t) in args.iter().enumerate() {
                        path.push(TypePath::Argument(i));
                        walk(t, test, path, out);
                        path.pop();
                    }
                }
                TypeExpr::Fn(args, ret) => {
                    for (i, parameter) in args.iter().enumerate() {
                        path.push(TypePath::Parameter(i));
                        walk(&parameter.ty, test, path, out);
                        path.pop();
                    }
                    path.push(TypePath::Return);
                    walk(ret, test, path, out);
                    path.pop();
                }
                _ => {}
            }
        }
        let mut result = Vec::new();
        walk(self, &predicate, &mut Vec::new(), &mut result);
        result
    }
}

/// A borrowed formatting view that leaves the underlying type unchanged.
struct TypeDisplay<'a, V, E> {
    /// The complete type tree to render.
    ty: &'a TypeExpr<V, E>,
    /// Optional display names for generic binders.
    symbols: Option<&'a dyn SymbolNames>,
    /// Select recovery leaves to highlight in diagnostic snippets.
    hole: Option<&'a dyn Fn(&E) -> bool>,
}

impl<V, E> fmt::Display for TypeDisplay<'_, V, E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let child = |ty| TypeDisplay {
            ty,
            symbols: self.symbols,
            hole: self.hole,
        };
        match self.ty {
            TypeExpr::Int => f.write_str("Int"),
            TypeExpr::Bool => f.write_str("Bool"),
            TypeExpr::Str => f.write_str("String"),
            TypeExpr::Unit => f.write_str("()"),
            TypeExpr::Unknown(e) => f.write_str(if self.hole.is_some_and(|p| p(e)) {
                "{unknown}"
            } else {
                "Unknown"
            }),
            TypeExpr::Var(_) => f.write_str("?T"),
            TypeExpr::Param(id) => match self.symbols.and_then(|s| s.symbol_name(*id)) {
                Some(name) => f.write_str(name),
                None => write!(f, "{id:?}"),
            },
            TypeExpr::App(name, args) => {
                write!(f, "{name}")?;
                if !args.is_empty() {
                    f.write_str("<")?;
                    for (i, t) in args.iter().enumerate() {
                        if i > 0 {
                            f.write_str(", ")?;
                        }
                        write!(f, "{}", child(t))?;
                    }
                    f.write_str(">")?;
                }
                Ok(())
            }
            TypeExpr::Fn(args, ret) => {
                f.write_str("Fn(")?;
                for (i, parameter) in args.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    if parameter.mutable {
                        f.write_str("mut ")?;
                    }
                    if let Some(name) = &parameter.name {
                        write!(f, "{name}: ")?;
                    }
                    write!(f, "{}", child(&parameter.ty))?;
                }
                write!(f, ") -> {}", child(ret))
            }
        }
    }
}

impl<V, E> fmt::Display for TypeExpr<V, E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        TypeDisplay {
            ty: self,
            symbols: None,
            hole: None,
        }
        .fmt(f)
    }
}

/// A complete declaration with neither inference variables nor recovery leaves.
pub type DeclaredType = TypeExpr<std::convert::Infallible, std::convert::Infallible>;

/// A generic binder with a spelling for diagnostics.
#[derive(Debug, Clone)]
pub struct GenericParameter {
    /// Unique binder identity; repeated uses refer to the same parameter.
    pub id: SymbolId,
    /// The source-visible spelling used for lookup and diagnostics.
    pub name: String,
}

/// A callable declaration whose binders are instantiated together at each use.
#[derive(Debug, Clone)]
pub struct FunctionSignature<T, P = SymbolId> {
    /// Generic binders in declaration order.
    pub type_parameters: Vec<P>,
    /// Positional parameters, including the receiver for instance methods.
    pub parameters: Vec<FunctionParameter<T>>,
    /// The value type produced by a normally completing call.
    pub result: T,
}

impl<T, P> FunctionSignature<T, P> {
    /// Assemble a signature from binders, positional parameters, and result.
    pub const fn new(
        type_parameters: Vec<P>,
        parameters: Vec<FunctionParameter<T>>,
        result: T,
    ) -> Self {
        Self {
            type_parameters,
            parameters,
            result,
        }
    }
}

/// A portable library signature with named generic binders.
pub type CallableSignature = FunctionSignature<DeclaredType, GenericParameter>;

/// A declared field, independent of its runtime storage.
#[derive(Debug, Clone)]
pub struct FieldDefinition {
    /// The source-visible spelling used for lookup and diagnostics.
    pub name: String,
    /// The field type, possibly referring to its enclosing definition's binders.
    pub ty: DeclaredType,
}

/// One named case of an enum definition.
#[derive(Debug, Clone)]
pub struct VariantDefinition {
    /// The source-visible spelling used for lookup and diagnostics.
    pub name: String,
    /// Payload fields in declaration order.
    pub fields: Vec<FieldDefinition>,
}

/// The declared shape of a nominal type, without runtime layout.
#[derive(Debug, Clone)]
pub enum DefinitionKind {
    /// An opaque backing type whose fields are not exposed.
    Native,
    /// A record with declared fields.
    Struct(Vec<FieldDefinition>),
    /// A nominal sum of declared variants.
    Enum(Vec<VariantDefinition>),
}

/// The access required to invoke a declared member.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Receiver {
    /// Called through the type without an instance receiver.
    Associated,
    /// Called with a receiver that need not be mutable.
    Shared,
    /// Called with a receiver that must be a mutable place.
    Mutable,
}

/// A callable member whose receiver, when present, is the first parameter.
#[derive(Debug, Clone)]
pub struct MethodDefinition {
    /// The source-visible spelling used for lookup and diagnostics.
    pub name: String,
    /// The checked callable contract, independent of the implementation.
    pub signature: CallableSignature,
    /// How the member is accessed and whether mutation is permitted.
    pub receiver: Receiver,
}

/// A nominal declaration shared by native and future source-defined types.
#[derive(Debug, Clone)]
pub struct TypeDefinition {
    /// Stable identity; equal display names do not imply equal types.
    pub identity: TypeName,
    /// Generic binders in the order expected by type applications.
    pub parameters: Vec<SymbolId>,
    /// Declared fields or variants, or an opaque native shape.
    pub kind: DefinitionKind,
    /// Members exposed to static checking.
    pub methods: Vec<MethodDefinition>,
}
