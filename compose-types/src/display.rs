//! Type presentation uses resolved names without changing semantic identities.
use crate::DiagnosticId;
use compose_resolve::{SymbolId, symbol::SymbolTable};
use std::fmt;

pub(crate) struct TypeDisplay<'a, T> {
    pub value: &'a T,
    pub symbols: Option<&'a SymbolTable>,
    /// Only holes owned by this annotation request render as placeholders.
    pub hole: Option<DiagnosticId>,
}

pub(crate) trait FormatType {
    fn fmt_type(
        &self,
        f: &mut fmt::Formatter<'_>,
        symbols: Option<&SymbolTable>,
        hole: Option<DiagnosticId>,
    ) -> fmt::Result;
}

impl<T: FormatType> fmt::Display for TypeDisplay<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.value.fmt_type(f, self.symbols, self.hole)
    }
}

pub(crate) fn parameter(
    id: SymbolId,
    f: &mut fmt::Formatter<'_>,
    symbols: Option<&SymbolTable>,
) -> fmt::Result {
    match symbols.and_then(|symbols| symbols.get(id)) {
        Some(symbol) => f.write_str(&symbol.name),
        None => write!(f, "{id:?}"),
    }
}
