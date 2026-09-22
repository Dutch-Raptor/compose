use crate::{DiagnosticId, TyVarId};
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::Span;

/// A type used while collecting/checking a body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ty {
    /// The initial signed integer type; numeric widths are a later extension.
    Int,
    /// Boolean values.
    Bool,
    /// The normal value type of `()` and explicitly discarded block results.
    Unit,
    /// A vector with one element type, possibly still being inferred.
    Vec(Box<Self>),
    /// Fixed-arity function: positional parameter types, followed by result type.
    Fn(Vec<Self>, Box<Self>),
    /// A rigid generic parameter identified by its resolved declaration.
    Param(SymbolId),
    /// Unavailable information accounted for by an existing diagnostic.
    Unknown(Unknown),
    /// A body-owned inference variable that later equalities can determine.
    Var(TyVarId),
}

impl Ty {
    /// Construct a vector type with the given element type.
    #[must_use]
    pub fn vector(element: Self) -> Self {
        Self::Vec(Box::new(element))
    }
    /// Construct a fixed-arity function type.
    #[must_use]
    pub fn function(parameters: Vec<Self>, result: Self) -> Self {
        Self::Fn(parameters, Box::new(result))
    }
}

/// Final type information, without live inference variables.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    /// The initial integer type.
    Int,
    /// Boolean values.
    Bool,
    /// The unit value `()`; distinct from no normal completion.
    Unit,
    /// Vector structure, retained even if its element type is unavailable.
    Vec(Box<Self>),
    /// Positional parameter types and result type, potentially containing Unknowns.
    Fn(Vec<Self>, Box<Self>),
    /// A fully known, abstract generic parameter; not an inference hole.
    Param(SymbolId),
    /// An unavailable leaf associated with one or more originating errors.
    Unknown(Unknown),
}

impl Type {
    /// Structural locations whose unavailable information is owned by this error.
    pub(crate) fn unknown_paths(&self, cause: DiagnosticId) -> Vec<Vec<TypePath>> {
        fn visit(
            ty: &Type,
            cause: DiagnosticId,
            path: &mut Vec<TypePath>,
            paths: &mut Vec<Vec<TypePath>>,
        ) {
            match ty {
                Type::Unknown(unknown) if unknown.causes.contains(&cause) => {
                    paths.push(path.clone())
                }
                Type::Vec(element) => {
                    path.push(TypePath::Element);
                    visit(element, cause, path, paths);
                    path.pop();
                }
                Type::Fn(parameters, result) => {
                    for (index, parameter) in parameters.iter().enumerate() {
                        path.push(TypePath::Parameter(index));
                        visit(parameter, cause, path, paths);
                        path.pop();
                    }
                    path.push(TypePath::Return);
                    visit(result, cause, path, paths);
                    path.pop();
                }
                _ => {}
            }
        }
        let mut paths = Vec::new();
        visit(self, cause, &mut Vec::new(), &mut paths);
        paths
    }

    /// Select a component of a frozen type. An empty path selects the whole type;
    /// a path incompatible with its structure has no component.
    #[must_use]
    pub fn at_path(&self, path: &[TypePath]) -> Option<&Self> {
        path.iter().try_fold(self, |ty, step| match (ty, step) {
            (Self::Vec(element), TypePath::Element) => Some(element.as_ref()),
            (Self::Fn(parameters, _), TypePath::Parameter(index)) => parameters.get(*index),
            (Self::Fn(_, result), TypePath::Return) => Some(result.as_ref()),
            _ => None,
        })
    }
}

/// A distinct unavailable type hole and the errors accounting for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Unknown {
    /// Original generic binder, if this hole came from instantiation.
    pub(crate) parameter: Option<SymbolId>,
    /// Original variable identity; distinct holes can share the same cause.
    pub(crate) variable: TyVarId,
    /// Existing diagnostics that account for this unavailable information.
    pub(crate) causes: Vec<DiagnosticId>,
}

impl Unknown {
    /// Originating diagnostics. Use the body's diagnostics for local causes or
    /// `FileCheckResult::diagnostics` when the body imports declaration errors.
    #[must_use]
    pub fn causes(&self) -> &[DiagnosticId] {
        &self.causes
    }
}

/// Why a source expression introduces a requirement; never changes unification rules.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OriginKind {
    /// Definition that owns an inference hole and its potential annotation request.
    Definition,
    /// An assignment's right-hand side.
    Assignment,
    /// An actual argument at a call site.
    Argument {
        /// Zero-based position in the call's argument list, not an identity.
        index: usize,
    },
    /// Explicit or implicit returned expression.
    Return,
    /// Initializer checked against an explicit type annotation.
    Annotation,
    /// A written type establishes a fact independently of an initializer or use.
    Declaration,
    /// The call expression itself, used for arity and non-callable failures.
    Call,
    /// Conditional expression required to be Bool.
    Condition,
    /// Normally completing branch value participating in a conditional join.
    BranchResult {
        /// Resolved expression identity of the enclosing conditional.
        conditional: ExprId,
        /// Zero-based branch position: then is 0, explicit else is 1.
        index: usize,
        /// Whether the missing else fixes the conditional's result to unit.
        implicit_else: bool,
    },
}

/// Result of submitting one equality; diagnostics remain owned by the body.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    /// Equality succeeded and its inference was committed.
    Satisfied,
    /// A concrete incompatibility rejected every tentative change in the equality.
    Conflicting,
    /// Unknown information prevented proof; independently known inference survived.
    Blocked,
}

/// Machine-readable classification independent of rendered diagnostic wording.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticKind {
    /// Two concrete or rigid types cannot be equated.
    Mismatch,
    /// An inference variable would transitively contain itself.
    InfiniteType,
    /// The callee has a known non-function type.
    NotCallable,
    /// Function parameter counts differ.
    Arity {
        /// Number of parameters required by the expected function type.
        expected: usize,
        /// Number of supplied arguments or parameters in the actual function type.
        actual: usize,
    },
    /// One definition still owns unaccounted-for inference holes.
    CannotInfer {
        /// Count of distinct unresolved representatives, not downstream uses.
        holes: usize,
    },
}

/// The information required by a particular typing failure.
///
/// Required data cannot be omitted or combined with an unrelated error kind.
///
/// ```compile_fail
/// use compose_types::{DiagnosticPayload, Type};
/// let error = DiagnosticPayload::Mismatch { expected: Type::Int };
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DiagnosticPayload {
    /// Incompatible types, including their full enclosing structure.
    /// The diagnostic's path identifies the conflicting component in both types.
    Mismatch {
        /// Full required type, frozen at failure before rollback.
        expected: Type,
        /// Full supplied type, frozen at failure before rollback.
        actual: Type,
    },
    /// An equality that would create a recursive type.
    InfiniteType {
        /// Required type, captured before rollback with unavailable leaves preserved.
        expected: Type,
        /// Supplied type that would complete the cycle.
        actual: Type,
    },
    /// A call whose callee is known to have a non-function type.
    NotCallable {
        /// The callee's known type.
        actual: Type,
    },
    /// The parameter counts of two function types do not match.
    Arity {
        /// Number of required parameters.
        expected: usize,
        /// Number of supplied arguments or parameters.
        actual: usize,
    },
    /// One definition still owns unaccounted-for inference holes.
    CannotInfer {
        /// Number of distinct unresolved representatives owned by the definition.
        holes: usize,
        /// Final shape of the defining expression, if recorded by the producer.
        /// Unknown identities and causes distinguish these holes from other errors.
        inferred: Option<Type>,
        /// A local annotation that can supply every missing type in this request.
        annotation: Option<AnnotationSuggestion>,
    },
}

/// Source location for an annotation on an unannotated local binding.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AnnotationSite {
    pub name: String,
    /// Identifier after which `: Type` can be inserted.
    pub name_span: Span,
    /// Declaration shown in the edit preview.
    pub declaration_span: Span,
}

/// A source edit target paired with its own full type, which can differ from
/// the type of an inner constructor that originally owned the missing hole.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AnnotationSuggestion {
    pub site: AnnotationSite,
    pub ty: Type,
}

impl DiagnosticPayload {
    /// Classify a payload without inspecting or cloning its type information.
    #[must_use]
    pub const fn kind(&self) -> DiagnosticKind {
        match *self {
            Self::Mismatch { .. } => DiagnosticKind::Mismatch,
            Self::InfiniteType { .. } => DiagnosticKind::InfiniteType,
            Self::NotCallable { .. } => DiagnosticKind::NotCallable,
            Self::Arity { expected, actual } => DiagnosticKind::Arity { expected, actual },
            Self::CannotInfer { holes, .. } => DiagnosticKind::CannotInfer { holes },
        }
    }
}

/// One step from an outer type to a component, for conflicts or annotation holes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum TypePath {
    /// Vector element type.
    Element,
    /// Zero-based positional function parameter; the number is not an identity.
    Parameter(usize),
    /// Function result type.
    Return,
}

/// Structured failure plus the source evidence retained by inference.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeDiagnostic {
    /// Identity in the owning body's diagnostics; also used by Unknown dependencies.
    pub id: DiagnosticId,
    /// Variant-specific information; every required field is present by construction.
    pub payload: DiagnosticPayload,
    /// Requirement that failed, or definition that needs an annotation.
    pub origin: Origin,
    /// The first establishment of the conflicting type fact, inferred or declared.
    /// A diagnostic has at most one inference explanation by construction.
    pub inference: Option<Box<InferenceEvidence>>,
    /// Structural route to the conflicting leaf; empty for an outer-type failure.
    pub path: Vec<TypePath>,
}

impl TypeDiagnostic {
    /// Classification derived from the payload, never stored independently.
    #[must_use]
    pub const fn kind(&self) -> DiagnosticKind {
        self.payload.kind()
    }
}

/// The accepted requirement or declaration that established the conflicting type fact.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InferenceEvidence {
    /// Establishment site, retaining declaration context and the source subject.
    pub origin: Origin,
    /// The known component involved in this conflict, not unrelated sibling facts.
    pub inferred: Type,
}

/// A written type requirement. This context explains an equality without
/// affecting its precedence, unification, or recovery behavior.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeRequirement {
    /// Exact annotation site, separate from the expression being checked.
    pub span: Span,
    /// Portable declared structure; contains no live body inference variables.
    pub ty: crate::DeclaredType,
}

/// A resolved source binding named in an explanation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InferenceSubject {
    /// Semantic identity; display spelling alone never decides equality.
    pub symbol: SymbolId,
    /// Source spelling supplied by the AST adapter.
    pub name: String,
}

/// Source-level form of a callable, used for argument-checking context.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CallableKind {
    /// An ordinary call, including a function stored in a local variable.
    Function,
    /// A call with an explicit receiver.
    Method,
}

/// The callable whose positional arguments are being checked.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CallSite {
    /// Callee expression, or the member name for a method call.
    pub callee: Span,
    /// Source form of the call, used to describe its argument list.
    pub kind: CallableKind,
}

/// Source provenance, independent of constraint scheduling and ID allocation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Origin {
    /// Identity supplied by name resolution or an AST-free fixture.
    pub expression: ExprId,
    /// Precise source range used for primary or supporting labels.
    pub span: Span,
    /// Explanation of the semantic requirement at this location.
    pub kind: OriginKind,
    /// Written expected type, when the producer has declaration context.
    pub requirement: Option<TypeRequirement>,
    /// Resolved binding being constrained, when the expression is a named value.
    pub subject: Option<InferenceSubject>,
    /// Enclosing call context, separate from the establishment of a type fact.
    pub call_site: Option<CallSite>,
}

impl Origin {
    /// Associate an expression and source range with a semantic requirement.
    #[must_use]
    pub const fn new(expression: ExprId, span: Span, kind: OriginKind) -> Self {
        Self {
            expression,
            span,
            kind,
            requirement: None,
            subject: None,
            call_site: None,
        }
    }

    /// Attach a written requirement without changing the equality's semantics.
    #[must_use]
    pub fn with_requirement(mut self, requirement: TypeRequirement) -> Self {
        self.requirement = Some(requirement);
        self
    }

    /// Identify the enclosing call without introducing an inference requirement.
    #[must_use]
    pub const fn with_call_site(mut self, call_site: CallSite) -> Self {
        self.call_site = Some(call_site);
        self
    }

    /// Identify the value whose type this operation constrains.
    #[must_use]
    pub fn with_subject(mut self, symbol: SymbolId, name: impl Into<String>) -> Self {
        self.subject = Some(InferenceSubject {
            symbol,
            name: name.into(),
        });
        self
    }
}

/// A declared generic signature. Parameters remain rigid while checking its body.
#[derive(Debug, Clone)]
pub struct Signature {
    /// Generic declarations freshly instantiated at each reference to this callable.
    pub type_parameters: Vec<SymbolId>,
    /// Fully declared positional parameter types; no inference variables or Unknowns.
    pub parameters: Vec<Ty>,
    /// Fully declared result, rigid while checking the function's own body.
    pub result: Ty,
}

impl Signature {
    /// Describe a declaration; the resolver validates completeness when registered.
    #[must_use]
    pub const fn new(type_parameters: Vec<SymbolId>, parameters: Vec<Ty>, result: Ty) -> Self {
        Self {
            type_parameters,
            parameters,
            result,
        }
    }

    pub(crate) fn validate(&self) {
        fn declared(ty: &Ty) -> bool {
            match ty {
                Ty::Var(_) | Ty::Unknown(_) => false,
                Ty::Vec(element) => declared(element),
                Ty::Fn(parameters, result) => parameters.iter().all(declared) && declared(result),
                _ => true,
            }
        }
        assert!(
            self.parameters.iter().all(declared) && declared(&self.result),
            "signature must be fully declared"
        );
    }
}

/// An already checked argument expression and its call-site provenance.
#[derive(Debug, Clone)]
pub struct Argument {
    /// Available type, which may still contain inference variables or Unknowns.
    pub ty: Ty,
    /// Location of the supplied value, used if the parameter equality fails.
    pub origin: Origin,
}

impl Argument {
    /// Pair an argument type with its origin.
    #[must_use]
    pub const fn new(ty: Ty, origin: Origin) -> Self {
        Self { ty, origin }
    }
}

/// Normal completion is independent of whether type information is available.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Completion {
    /// A normally completing expression supplies a value with this type.
    Value(Ty),
    /// Control flow does not produce a normal value, for example an explicit return.
    NoNormalValue,
}

/// A checked branch supplied to a conditional join.
#[derive(Debug, Clone)]
pub struct Branch {
    /// Whether the arm supplies a normal value and, if so, its type.
    pub completion: Completion,
    /// The arm's result location; joining replaces its kind with branch provenance.
    pub origin: Origin,
}

impl Branch {
    /// A branch whose normal result participates in the join equality.
    #[must_use]
    pub const fn value(ty: Ty, origin: Origin) -> Self {
        Self {
            completion: Completion::Value(ty),
            origin,
        }
    }
    /// The producer has already checked any return operand against its signature.
    #[must_use]
    pub const fn returning(origin: Origin) -> Self {
        Self {
            completion: Completion::NoNormalValue,
            origin,
        }
    }
}
