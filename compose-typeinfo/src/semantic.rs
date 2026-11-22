//! Shared type structure. The phase parameters keep live inference out of declarations and results.
//!
//! Choose the [`TypeExpr`] variable and error payloads for the phase that owns the
//! value. Declarations use the provided [`crate::semantic::DeclaredType`] alias; inference supplies
//! live variables, and completed results use an uninhabited variable payload.
use crate::{AssociatedTypeId, FunctionParameterSlot, TypeArgumentSlot, TypeName, TypeParameterId};
use std::fmt;

/// A type tree shared by declarations, inference, and checked results.
/// `V` and `E` select the variable and recovery payloads allowed in each phase.
#[derive(Debug, Clone)]
pub enum TypeExpr<V, E> {
    /// The core integer type.
    Int,
    /// The core branching type.
    Bool,
    /// The core string type.
    Str,
    /// The value of normally completing statements and loops.
    Unit,
    /// The uninhabited bottom type: evaluation cannot produce a value.
    Never,
    /// A nominal definition applied to arguments in declaration order.
    App(TypeName, Vec<Self>),
    /// A structural function type: positional parameters and result.
    Fn(Vec<FunctionParameter<Self>>, Box<Self>),
    /// A rigid generic binder, distinct from an inference variable.
    Param(TypeParameterId),
    /// An unavailable type carrying phase-specific recovery information.
    Unknown(E),
    /// A live inference variable; unavailable in declarations and final results.
    Var(V),
    /// An associated type selected by the implementation of an applied interface.
    ///
    /// A projection whose target is a rigid binder stays symbolic. Producers replace a
    /// projection whose implementation is known with that implementation's assignment.
    Projection(Box<Projection<Self>>),
}

/// The associated type `member` of `target`'s implementation of `interface<arguments>`.
///
/// Identity is the target, the fully applied interface, and the member declaration;
/// two projections with equal parts denote the same type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Projection<T> {
    /// Type whose implementation supplies the member.
    pub target: T,
    /// Interface that declares the member.
    pub interface: TypeName,
    /// Interface application arguments in declaration order, excluding `Self`.
    pub arguments: Vec<T>,
    /// Declaration selected from the implementation.
    pub member: AssociatedTypeId,
}

impl<T> Projection<T> {
    /// Converts the target and interface arguments while preserving the selected member.
    pub fn map<U>(&self, mut convert: impl FnMut(&T) -> U) -> Projection<U> {
        Projection {
            target: convert(&self.target),
            interface: self.interface.clone(),
            arguments: self.arguments.iter().map(&mut convert).collect(),
            member: self.member,
        }
    }

    /// Converts the target and interface arguments, stopping at the first failure.
    ///
    /// # Errors
    ///
    /// Returns the first error produced by `convert`.
    pub fn try_map<U, Error>(
        &self,
        mut convert: impl FnMut(&T) -> Result<U, Error>,
    ) -> Result<Projection<U>, Error> {
        Ok(Projection {
            target: convert(&self.target)?,
            interface: self.interface.clone(),
            arguments: self
                .arguments
                .iter()
                .map(&mut convert)
                .collect::<Result<_, _>>()?,
            member: self.member,
        })
    }

    /// Iterates the target followed by the interface arguments.
    pub fn components(&self) -> impl Iterator<Item = &T> {
        std::iter::once(&self.target).chain(&self.arguments)
    }
}

impl<V: PartialEq, E: PartialEq> PartialEq for TypeExpr<V, E> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Int, Self::Int)
            | (Self::Bool, Self::Bool)
            | (Self::Str, Self::Str)
            | (Self::Unit, Self::Unit)
            | (Self::Never, Self::Never) => true,
            (Self::Param(a), Self::Param(b)) => a == b,
            (Self::Unknown(a), Self::Unknown(b)) => a == b,
            (Self::Var(a), Self::Var(b)) => a == b,
            (Self::App(a, x), Self::App(b, y)) => a == b && x == y,
            (Self::Projection(a), Self::Projection(b)) => a == b,
            (Self::Fn(a, x), Self::Fn(b, y)) => {
                x == y
                    && align_parameters(a, b).is_some_and(|pairs| {
                        pairs
                            .into_iter()
                            .all(|pair| pair.expected.ty == pair.actual.ty)
                    })
            }
            _ => false,
        }
    }
}
impl<V: Eq, E: Eq> Eq for TypeExpr<V, E> {}

/// The argument matching capability of a callable parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ParameterMode {
    #[default]
    /// Consumes exactly one argument at its declared position.
    Positional,
    /// Consumes zero or more positional arguments.
    Variadic,
    /// May be omitted and supplied by its declared name.
    OptionalNamed,
}

/// One callable parameter.
#[derive(Debug, Clone)]
pub struct FunctionParameter<T> {
    /// Optional source name, used to explain callable contracts.
    pub name: Option<String>,
    /// The value type accepted by this parameter.
    pub ty: T,
    /// Argument-matching behavior used by calls and signature equality.
    pub mode: ParameterMode,
}

impl<T: PartialEq> PartialEq for FunctionParameter<T> {
    fn eq(&self, other: &Self) -> bool {
        self.ty == other.ty
            && self.mode == other.mode
            && (self.mode != ParameterMode::OptionalNamed || self.name == other.name)
    }
}

impl<T: Eq> Eq for FunctionParameter<T> {}

/// Corresponding parameters after callable-shape validation.
pub struct ParameterPair<'a, 'b, T, U> {
    /// Position used to explain a mismatch in the expected callable.
    pub slot: FunctionParameterSlot,
    /// Position of the matching parameter in the actual callable.
    pub actual_slot: FunctionParameterSlot,
    /// Parameter in the expected callable's declaration order.
    pub expected: &'a FunctionParameter<T>,
    /// Matching parameter, which may occupy a different optional-named slot.
    pub actual: &'b FunctionParameter<U>,
}

/// Aligns callable parameters independently of their value types.
///
/// Positional and variadic slots align by position and ignore authored labels.
/// Optional-named slots align by name, irrespective of declaration order. Each
/// actual parameter is matched exactly once; incompatible shapes return `None`.
#[must_use]
pub fn align_parameters<'a, 'b, T, U>(
    expected: &'a [FunctionParameter<T>],
    actual: &'b [FunctionParameter<U>],
) -> Option<Vec<ParameterPair<'a, 'b, T, U>>> {
    if expected.len() != actual.len() {
        return None;
    }
    let mut used = vec![false; actual.len()];
    expected
        .iter()
        .enumerate()
        .map(|(index, parameter)| {
            let actual_index = if parameter.mode == ParameterMode::OptionalNamed {
                actual.iter().enumerate().position(|(slot, candidate)| {
                    !used[slot]
                        && candidate.mode == parameter.mode
                        && candidate.name == parameter.name
                })?
            } else {
                index
            };
            let candidate = &actual[actual_index];
            if used[actual_index] || parameter.mode != candidate.mode {
                return None;
            }
            used[actual_index] = true;
            Some(ParameterPair {
                slot: FunctionParameterSlot::from_index(index),
                actual_slot: FunctionParameterSlot::from_index(actual_index),
                expected: parameter,
                actual: candidate,
            })
        })
        .collect()
}

impl<T> FunctionParameter<T> {
    /// Create a positional parameter with an optional source name.
    pub const fn new(name: Option<String>, ty: T) -> Self {
        Self {
            name,
            ty,
            mode: ParameterMode::Positional,
        }
    }

    /// Create an unnamed shared parameter.
    pub const fn positional(ty: T) -> Self {
        Self::new(None, ty)
    }

    /// Creates a parameter that consumes the remaining positional arguments.
    pub const fn variadic(name: Option<String>, ty: T) -> Self {
        Self {
            name,
            ty,
            mode: ParameterMode::Variadic,
        }
    }

    /// Creates an optional named parameter.
    pub const fn optional(name: String, ty: T) -> Self {
        Self {
            name: Some(name),
            ty,
            mode: ParameterMode::OptionalNamed,
        }
    }

    /// Copies this parameter's name and mode while replacing its type.
    pub fn map_type<U>(&self, ty: U) -> FunctionParameter<U> {
        FunctionParameter {
            name: self.name.clone(),
            ty,
            mode: self.mode,
        }
    }
}

/// Validate the ordered positional, variadic, then optional-named regions.
///
/// # Errors
///
/// Returns a description when names repeat or parameter modes occur out of order.
pub fn validate_parameters<T>(parameters: &[FunctionParameter<T>]) -> Result<(), String> {
    let mut saw_variadic = false;
    let mut saw_named = false;
    let mut names = std::collections::BTreeSet::new();
    for parameter in parameters {
        if let Some(name) = &parameter.name
            && !names.insert(name)
        {
            return Err(format!("duplicate parameter `{name}`"));
        }
        match parameter.mode {
            ParameterMode::Positional if saw_variadic || saw_named => {
                return Err(
                    "positional parameters must precede variadic and named parameters".into(),
                );
            }
            ParameterMode::Variadic if saw_variadic || saw_named => {
                return Err(
                    "at most one variadic parameter is allowed, before named parameters".into(),
                );
            }
            ParameterMode::Variadic => saw_variadic = true,
            ParameterMode::OptionalNamed => {
                saw_named = true;
                parameter
                    .name
                    .as_ref()
                    .ok_or("named parameter requires a name")?;
            }
            ParameterMode::Positional => {}
        }
    }
    Ok(())
}

/// Match each supplied argument to its declared parameter without evaluating values.
///
/// # Errors
///
/// Returns a description when the signature is invalid or the supplied argument
/// names and positions cannot be matched to it.
pub fn match_arguments<T>(
    parameters: &[FunctionParameter<T>],
    arguments: &[Option<String>],
) -> Result<Vec<FunctionParameterSlot>, String> {
    validate_parameters(parameters)?;
    let positional_parameters: Vec<_> = parameters
        .iter()
        .enumerate()
        .filter(|(_, parameter)| parameter.mode == ParameterMode::Positional)
        .map(|(index, _)| FunctionParameterSlot::from_index(index))
        .collect();
    let variadic_parameter = parameters
        .iter()
        .position(|parameter| parameter.mode == ParameterMode::Variadic)
        .map(FunctionParameterSlot::from_index);
    let mut positional_count = 0;
    let mut saw_named = false;
    let mut seen_names = std::collections::BTreeSet::new();
    let mut parameter_indices = Vec::with_capacity(arguments.len());

    for argument in arguments {
        if let Some(name) = argument {
            saw_named = true;
            if !seen_names.insert(name) {
                return Err(format!("duplicate named argument `{name}`"));
            }
            parameter_indices.push(
                parameters
                    .iter()
                    .position(|parameter| {
                        parameter.mode == ParameterMode::OptionalNamed
                            && parameter.name.as_ref() == Some(name)
                    })
                    .map(FunctionParameterSlot::from_index)
                    .ok_or_else(|| format!("unknown named argument `{name}`"))?,
            );
        } else {
            if saw_named {
                return Err("positional arguments must precede named arguments".into());
            }
            parameter_indices.push(
                positional_parameters
                    .get(positional_count)
                    .copied()
                    .or(variadic_parameter)
                    .ok_or("too many positional arguments")?,
            );
            positional_count += 1;
        }
    }

    if positional_count < positional_parameters.len() {
        return Err(format!(
            "expected {} positional arguments, found {positional_count}",
            positional_parameters.len()
        ));
    }
    Ok(parameter_indices)
}

/// Recovery information retained when a type cannot be determined.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unknown<V, C> {
    /// The generic binder that introduced this hole, when known.
    pub parameter: Option<TypeParameterId>,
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
    Argument(TypeArgumentSlot),
    /// A function parameter by call order.
    Parameter(FunctionParameterSlot),
    /// The result of a function type.
    Return,
}

/// A name lookup supplied by a consumer, without a dependency on its resolver.
pub trait SymbolNames {
    /// Look up a display spelling; missing names fall back to the symbol identity.
    fn symbol_name(&self, id: TypeParameterId) -> Option<&str>;

    /// Look up an associated type's spelling; missing names fall back to its identity.
    fn associated_type_name(&self, _id: AssociatedTypeId) -> Option<&str> {
        None
    }
}

impl<V, E> TypeExpr<V, E> {
    /// Convert phase payloads while preserving nominal identities and tree shape.
    pub fn map_leaves<W, F>(
        &self,
        variable: &mut impl FnMut(&V) -> W,
        error: &mut impl FnMut(&E) -> F,
    ) -> TypeExpr<W, F> {
        match self {
            Self::Projection(projection) => TypeExpr::Projection(Box::new(
                projection.map(|component| component.map_leaves(variable, error)),
            )),
            Self::Int => TypeExpr::Int,
            Self::Bool => TypeExpr::Bool,
            Self::Str => TypeExpr::Str,
            Self::Unit => TypeExpr::Unit,
            Self::Never => TypeExpr::Never,
            Self::Param(id) => TypeExpr::Param(*id),
            Self::Var(v) => TypeExpr::Var(variable(v)),
            Self::Unknown(e) => TypeExpr::Unknown(error(e)),
            Self::App(name, args) => TypeExpr::App(
                name.clone(),
                args.iter().map(|t| t.map_leaves(variable, error)).collect(),
            ),
            Self::Fn(args, ret) => TypeExpr::Fn(
                args.iter()
                    .map(|parameter| parameter.map_type(parameter.ty.map_leaves(variable, error)))
                    .collect(),
                Box::new(ret.map_leaves(variable, error)),
            ),
        }
    }

    /// Build a nominal application; callers are responsible for checking arity.
    #[must_use]
    pub const fn app(name: TypeName, arguments: Vec<Self>) -> Self {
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

    /// Build a structural callable type with parameter names.
    pub fn function_with_parameters(
        parameters: Vec<FunctionParameter<Self>>,
        result: Self,
    ) -> Self {
        Self::Fn(parameters, Box::new(result))
    }

    /// Follow a diagnostic path, returning `None` if its shape no longer matches.
    pub fn at_path(&self, path: &[TypePath]) -> Option<&Self> {
        path.iter().try_fold(self, |ty, step| match (ty, step) {
            (Self::App(_, args), TypePath::Argument(slot)) => args.get(slot.index()),
            (Self::Fn(args, _), TypePath::Parameter(slot)) => {
                args.get(slot.index()).map(|parameter| &parameter.ty)
            }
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
            hole_name: None,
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
            hole_name: None,
        }
    }

    /// Format selected recovery leaves as numbered inference variables.
    pub fn display_with_hole_names<'a, N: SymbolNames>(
        &'a self,
        symbols: Option<&'a N>,
        hole_name: &'a dyn Fn(&E) -> Option<usize>,
    ) -> impl fmt::Display + 'a {
        TypeDisplay {
            ty: self,
            symbols: symbols.map(|s| s as &dyn SymbolNames),
            hole: None,
            hole_name: Some(hole_name),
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
                        path.push(TypePath::Argument(TypeArgumentSlot::from_index(i)));
                        walk(t, test, path, out);
                        path.pop();
                    }
                }
                TypeExpr::Fn(args, ret) => {
                    for (i, parameter) in args.iter().enumerate() {
                        path.push(TypePath::Parameter(FunctionParameterSlot::from_index(i)));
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

type HoleNamer<'a, E> = &'a dyn Fn(&E) -> Option<usize>;

/// A borrowed formatting view that leaves the underlying type unchanged.
struct TypeDisplay<'a, V, E> {
    /// The complete type tree to render.
    ty: &'a TypeExpr<V, E>,
    /// Optional display names for generic binders.
    symbols: Option<&'a dyn SymbolNames>,
    /// Select recovery leaves to highlight in diagnostic snippets.
    hole: Option<&'a dyn Fn(&E) -> bool>,
    /// Assign stable display identities to selected recovery leaves.
    hole_name: Option<HoleNamer<'a, E>>,
}

impl<V, E> fmt::Display for TypeDisplay<'_, V, E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let child = |ty| TypeDisplay {
            ty,
            symbols: self.symbols,
            hole: self.hole,
            hole_name: self.hole_name,
        };
        match self.ty {
            TypeExpr::Projection(projection) => {
                write!(
                    f,
                    "<{} as {}",
                    child(&projection.target),
                    projection.interface
                )?;
                if !projection.arguments.is_empty() {
                    f.write_str("<")?;
                    for (i, t) in projection.arguments.iter().enumerate() {
                        if i > 0 {
                            f.write_str(", ")?;
                        }
                        write!(f, "{}", child(t))?;
                    }
                    f.write_str(">")?;
                }
                match self
                    .symbols
                    .and_then(|s| s.associated_type_name(projection.member))
                {
                    Some(name) => write!(f, ">::{name}"),
                    None => write!(f, ">::{:?}", projection.member),
                }
            }
            TypeExpr::Int => f.write_str("Int"),
            TypeExpr::Bool => f.write_str("Bool"),
            TypeExpr::Str => f.write_str("String"),
            TypeExpr::Unit => f.write_str("()"),
            TypeExpr::Never => f.write_str("!"),
            TypeExpr::Unknown(e) => {
                if let Some(index) = self.hole_name.and_then(|name| name(e)) {
                    write!(f, "?T{index}")
                } else {
                    f.write_str(if self.hole.is_some_and(|p| p(e)) {
                        "{unknown}"
                    } else {
                        "Unknown"
                    })
                }
            }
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
                f.write_str("fn(")?;
                for (i, parameter) in args.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    if parameter.mode == ParameterMode::Variadic {
                        f.write_str("...")?;
                    }
                    if parameter.mode == ParameterMode::OptionalNamed {
                        write!(f, "{}?: ", parameter.name.as_deref().unwrap_or("_"))?;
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
            hole_name: None,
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
    pub id: TypeParameterId,
    /// The source-visible spelling used for lookup and diagnostics.
    pub name: String,
}

/// A callable declaration whose binders are instantiated together at each use.
#[derive(Debug, Clone)]
pub struct FunctionSignature<T, P = TypeParameterId> {
    /// Generic binders in declaration order.
    pub type_parameters: Vec<P>,
    /// Positional parameters, including the receiver for instance methods.
    pub parameters: Vec<FunctionParameter<T>>,
    /// The value type produced by a normally completing call.
    pub result: T,
    /// Conjunctive interface requirements, instantiated together with this signature.
    pub bounds: Vec<(T, T, EvidenceMode)>,
    /// Associated type equalities that callers must satisfy and the body may assume,
    /// such as `Item = Int` in `C: Container<Item = Int>`.
    pub bindings: Vec<AssociatedBinding<T>>,
}

/// An associated type fixed by a bound, as `Item = Int` fixes `<C as Container>::Item`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssociatedBinding<T> {
    /// The associated type being fixed.
    pub projection: Projection<T>,
    /// The type the associated type must equal.
    pub ty: T,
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
            bounds: Vec::new(),
            bindings: Vec::new(),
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
    /// An existential interface with dynamically callable receiver methods.
    Interface,
    /// An opaque backing type whose fields are not exposed.
    Native,
    /// A record with declared fields.
    Struct(Vec<FieldDefinition>),
    /// A nominal sum of declared variants.
    Enum(Vec<VariantDefinition>),
}

/// Stable identity of the core Display interface, shared by native signatures.
pub fn display_identity() -> TypeName {
    static ID: std::sync::LazyLock<TypeName> =
        std::sync::LazyLock::new(|| TypeName::new("Display"));
    ID.clone()
}

/// The core formatting contract uses the same implementing-Self evidence as source interfaces.
#[must_use]
pub fn display_definition() -> TypeDefinition {
    static SELF: std::sync::LazyLock<TypeParameterId> =
        std::sync::LazyLock::new(TypeParameterId::fresh);
    let self_type = DeclaredType::Param(*SELF);
    TypeDefinition {
        identity: display_identity(),
        parameters: vec![],
        kind: DefinitionKind::Interface,
        methods: vec![MethodDefinition {
            name: "display".into(),
            receiver: Receiver::Shared,
            signature: CallableSignature {
                type_parameters: vec![GenericParameter {
                    id: *SELF,
                    name: "Self".into(),
                }],
                parameters: vec![FunctionParameter::positional(self_type.clone())],
                result: DeclaredType::Str,
                bounds: vec![(
                    self_type,
                    DeclaredType::App(display_identity(), vec![]),
                    EvidenceMode::Dynamic,
                )],
                bindings: vec![],
            },
        }],
    }
}

/// Fixed language identity used by == and !=, independent of lexical imports.
pub fn partial_eq_identity() -> TypeName {
    static ID: std::sync::LazyLock<TypeName> =
        std::sync::LazyLock::new(|| TypeName::new("PartialEq"));
    ID.clone()
}

#[must_use]
/// Builds the language-core `PartialEq<Rhs>` interface declaration.
///
/// Repeated calls preserve the nominal interface and binder identities.
pub fn partial_eq_definition() -> TypeDefinition {
    static SELF: std::sync::LazyLock<TypeParameterId> =
        std::sync::LazyLock::new(TypeParameterId::fresh);
    static RHS: std::sync::LazyLock<TypeParameterId> =
        std::sync::LazyLock::new(TypeParameterId::fresh);
    let application = DeclaredType::App(partial_eq_identity(), vec![DeclaredType::Param(*RHS)]);
    let self_type = DeclaredType::Param(*SELF);
    TypeDefinition {
        identity: partial_eq_identity(),
        parameters: vec![*RHS],
        kind: DefinitionKind::Interface,
        methods: vec![MethodDefinition {
            name: "eq".into(),
            receiver: Receiver::Shared,
            signature: CallableSignature {
                type_parameters: vec![
                    GenericParameter {
                        id: *SELF,
                        name: "Self".into(),
                    },
                    GenericParameter {
                        id: *RHS,
                        name: "Rhs".into(),
                    },
                ],
                parameters: vec![
                    FunctionParameter::positional(self_type.clone()),
                    FunctionParameter::positional(DeclaredType::Param(*RHS)),
                ],
                result: DeclaredType::Bool,
                bounds: vec![(self_type, application, EvidenceMode::Dynamic)],
                bindings: vec![],
            },
        }],
    }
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
    pub parameters: Vec<TypeParameterId>,
    /// Declared fields or variants, or an opaque native shape.
    pub kind: DefinitionKind,
    /// Members exposed to static checking.
    pub methods: Vec<MethodDefinition>,
}

/// A coherent interface implementation template, including required evidence.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum EvidenceMode {
    /// The relationship guarantees only dynamically callable members.
    #[default]
    Dynamic,
    /// The relationship is selected from the implementing type.
    Concrete,
}

/// Why finite implementation evidence could not be established.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EvidenceFailure {
    /// No implementation applies to the requested relationship.
    Missing,
    /// Establishing the relationship revisited an active proof goal.
    Cycle,
    /// The bounded proof search exhausted its remaining depth.
    Exhausted,
}

/// A coherent interface implementation template, including required evidence.
#[derive(Debug, Clone)]
pub struct InterfaceImplementation<T = DeclaredType> {
    /// Interface provided by this witness.
    pub interface: T,
    /// Concrete type pattern; generic parameters are instantiated by matching.
    pub target: T,
    /// Bounds required for the substituted target parameters.
    pub bounds: Vec<(T, T, EvidenceMode)>,
}
