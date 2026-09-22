//! Portable declarations contain no body-owned inference variables.
use crate::display::{FormatType, TypeDisplay, parameter};
use crate::{DiagnosticId, Origin, Ty, TypeResolver};
use compose_resolve::SymbolId;
use compose_resolve::symbol::SymbolTable;
use std::collections::BTreeMap;

/// A declared type that can be instantiated independently in any body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclaredType {
    /// The initial integer type.
    Int,
    /// Boolean values.
    Bool,
    /// The unit type `()`.
    Unit,
    /// Vector structure, retained around erroneous element annotations.
    Vec(Box<Self>),
    /// Positional parameter types and declared result.
    Fn(Vec<Self>, Box<Self>),
    /// A resolved generic binder, rigid while checking its definition.
    Param(SymbolId),
    /// A missing/invalid annotation leaf; the file owns its diagnostic.
    Error(DiagnosticId),
}

/// Fully collected before any body checks, including invalid annotation leaves.
#[derive(Debug, Clone)]
pub struct DeclaredSignature {
    /// Own generic binders; enclosing function parameters are never captured.
    pub type_parameters: Vec<SymbolId>,
    /// Parameter types in source/argument order.
    pub parameters: Vec<DeclaredType>,
    /// The declared result, independent of body validity.
    pub result: DeclaredType,
}

impl DeclaredType {
    pub(crate) fn lower(
        &self,
        solver: &mut TypeResolver,
        origin: &Origin,
        substitutions: &BTreeMap<SymbolId, Ty>,
    ) -> Ty {
        match self {
            Self::Int => Ty::Int,
            Self::Bool => Ty::Bool,
            Self::Unit => Ty::Unit,
            Self::Vec(element) => Ty::vector(element.lower(solver, origin, substitutions)),
            Self::Fn(parameters, result) => Ty::function(
                parameters
                    .iter()
                    .map(|p| p.lower(solver, origin, substitutions))
                    .collect(),
                result.lower(solver, origin, substitutions),
            ),
            Self::Param(id) => substitutions.get(id).cloned().unwrap_or(Ty::Param(*id)),
            Self::Error(cause) => solver.import_error(*cause, origin.clone()),
        }
    }
}
impl DeclaredSignature {
    pub(crate) fn instantiate(&self, solver: &mut TypeResolver, origin: &Origin) -> Ty {
        let substitutions = self
            .type_parameters
            .iter()
            .map(|id| (*id, solver.fresh_parameter(*id, origin.clone())))
            .collect();
        DeclaredType::Fn(self.parameters.clone(), Box::new(self.result.clone())).lower(
            solver,
            origin,
            &substitutions,
        )
    }
}

impl std::fmt::Display for DeclaredType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.fmt_type(f, None, None)
    }
}

impl DeclaredType {
    /// Display source names using the owning file's symbols, falling back to
    /// debug identities when resolution information is unavailable.
    #[must_use]
    pub fn display_with_symbols<'a>(
        &'a self,
        symbols: Option<&'a SymbolTable>,
    ) -> impl std::fmt::Display + 'a {
        TypeDisplay {
            value: self,
            symbols,
            hole: None,
        }
    }
}

impl FormatType for DeclaredType {
    fn fmt_type(
        &self,
        f: &mut std::fmt::Formatter<'_>,
        symbols: Option<&SymbolTable>,
        _hole: Option<DiagnosticId>,
    ) -> std::fmt::Result {
        match self {
            Self::Int => f.write_str("Int"),
            Self::Bool => f.write_str("Bool"),
            Self::Unit => f.write_str("()"),
            Self::Error(_) => f.write_str("Unknown"),
            Self::Param(id) => parameter(*id, f, symbols),
            Self::Vec(element) => write!(f, "Vec<{}>", element.display_with_symbols(symbols)),
            Self::Fn(parameters, result) => {
                f.write_str("Fn(")?;
                for (index, parameter) in parameters.iter().enumerate() {
                    if index > 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{}", parameter.display_with_symbols(symbols))?;
                }
                write!(f, ") -> {}", result.display_with_symbols(symbols))
            }
        }
    }
}
