//! Public type-checking inputs, outputs, origins, and structured diagnostics.

use crate::{DiagnosticId, TyVarId};
use compose_resolve::{ExprId, SymbolId};
use compose_syntax::Span;

compose_utils::define_dense_id! {
    /// Position of an argument within one authored call.
    pub struct CallArgumentSlot;
}

compose_utils::define_dense_id! {
    /// Position of a branch within one conditional expression.
    pub struct ConditionalBranchSlot;
}

/// A body-local type that may still contain inference variables.
pub type Ty = compose_typeinfo::TypeExpr<TyVarId, Unknown>;
/// A checked result with recovery information but no live inference variables.
pub type Type = compose_typeinfo::TypeExpr<std::convert::Infallible, Unknown>;
/// Diagnostic causes and identity retained for an unresolved type hole.
pub type Unknown = compose_typeinfo::semantic::Unknown<TyVarId, DiagnosticId>;
pub use compose_typeinfo::TypePath;

/// Why a source expression introduces a requirement; never changes unification rules.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OriginKind {
    /// Definition that owns an inference hole and its potential annotation request.
    Definition,
    /// An assignment's right-hand side.
    Assignment,
    /// An actual argument at a call site.
    Argument {
        /// Position in the call's authored argument list.
        index: CallArgumentSlot,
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
        /// Branch position: then is 0, explicit else begins at 1.
        index: ConditionalBranchSlot,
        /// Whether the missing else fixes the conditional's result to unit.
        implicit_else: bool,
    },
}

impl OriginKind {
    /// Identifies an argument requirement by its authored call position.
    #[must_use]
    pub fn argument(index: usize) -> Self {
        Self::Argument {
            index: CallArgumentSlot::from_index(index),
        }
    }

    /// Identifies a conditional result requirement by its branch position.
    #[must_use]
    pub fn branch_result(conditional: ExprId, index: usize, implicit_else: bool) -> Self {
        Self::BranchResult {
            conditional,
            index: ConditionalBranchSlot::from_index(index),
            implicit_else,
        }
    }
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
    /// No direct witness satisfies a required interface.
    MissingImplementation {
        /// Type that must provide the implementation.
        actual: Type,
        /// Interface contract requested by the operation.
        interface: Type,
        /// Whether selection required concrete rather than dynamic evidence.
        concrete: bool,
        /// Why evidence search could not establish the relationship.
        failure: compose_typeinfo::EvidenceFailure,
    },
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
    /// Binding name shown in the suggested annotation.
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
    /// Source location at which the annotation can be inserted.
    pub site: AnnotationSite,
    /// Fully resolved type to write in the annotation.
    pub ty: Type,
}

impl DiagnosticPayload {
    /// Classify a payload without inspecting or cloning its type information.
    #[must_use]
    pub const fn kind(&self) -> DiagnosticKind {
        match *self {
            Self::Mismatch { .. } | Self::MissingImplementation { .. } => DiagnosticKind::Mismatch,
            Self::InfiniteType { .. } => DiagnosticKind::InfiniteType,
            Self::NotCallable { .. } => DiagnosticKind::NotCallable,
            Self::Arity { expected, actual } => DiagnosticKind::Arity { expected, actual },
            Self::CannotInfer { holes, .. } => DiagnosticKind::CannotInfer { holes },
        }
    }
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

/// A solver-facing signature whose declared shape is validated before use.
pub type Signature = compose_typeinfo::FunctionSignature<Ty>;
/// Enforce that reusable signatures contain no body-owned inference state.
pub(crate) trait SignatureValidity {
    /// Panic if any parameter or result contains an inference or recovery leaf.
    fn validate(&self);
}
impl SignatureValidity for Signature {
    fn validate(&self) {
        fn declared(ty: &Ty) -> bool {
            match ty {
                Ty::Var(_) | Ty::Unknown(_) => false,
                Ty::App(_, arguments) => arguments.iter().all(declared),
                Ty::Fn(parameters, result) => {
                    parameters.iter().all(|parameter| declared(&parameter.ty)) && declared(result)
                }
                _ => true,
            }
        }
        assert!(
            self.parameters
                .iter()
                .all(|parameter| declared(&parameter.ty))
                && declared(&self.result),
            "signature must be fully declared"
        );
    }
}

/// An already checked argument expression and its call-site provenance.
#[derive(Debug, Clone)]
pub struct Argument {
    /// Supplied argument name, or `None` for a positional argument.
    pub name: Option<String>,
    /// Available type, which may still contain inference variables or Unknowns.
    pub ty: Ty,
    /// Location of the supplied value, used if the parameter equality fails.
    pub origin: Origin,
}

impl Argument {
    /// Pair an argument type with its origin.
    #[must_use]
    pub const fn new(ty: Ty, origin: Origin) -> Self {
        Self {
            ty,
            origin,
            name: None,
        }
    }
}

/// A checked expression's type information and normal completion.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Completion {
    /// A normally completing expression supplies a value with this type.
    Value(Ty),
    /// No typeable value is available, for example for an explicit return statement.
    NoNormalValue,
    /// A type is available for checking, but evaluation cannot produce a normal value.
    ///
    /// This includes an explicit tail expression after a terminating statement and
    /// expressions whose operands do not complete. The type still participates in
    /// ordinary type constraints, while the expression remains non-completing at runtime.
    UnreachableValue(Ty),
}

impl Completion {
    /// Return the available type for ordinary type checking, if there is one.
    #[must_use]
    pub const fn type_for_check(&self) -> Option<&Ty> {
        match self {
            Self::Value(ty) | Self::UnreachableValue(ty) => Some(ty),
            Self::NoNormalValue => None,
        }
    }

    /// Whether evaluation can produce a value and continue normally.
    #[must_use]
    pub const fn completes_normally(&self) -> bool {
        matches!(self, Self::Value(ty) if !matches!(ty, Ty::Never))
    }
}

/// A checked branch supplied to a conditional join.
#[derive(Debug, Clone)]
pub struct Branch {
    /// Whether the arm supplies a normally reachable value, a dead syntactic tail,
    /// or no typeable value.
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
    /// A branch with a typed tail that cannot be reached at runtime.
    #[must_use]
    pub const fn unreachable_value(ty: Ty, origin: Origin) -> Self {
        Self {
            completion: Completion::UnreachableValue(ty),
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
