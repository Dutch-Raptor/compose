//! Static namespace descriptions adapted from library declarations and legacy bindings.

use crate::{Library, Value};
use ecow::EcoString;
use std::collections::BTreeMap;

/// Namespace role available without inspecting an execution value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum GlobalKind {
    /// A global value with no declaration-specific namespace behavior.
    Value,
    /// A callable declaration.
    Function,
    /// A type declaration or primitive type alias.
    Type,
    /// A namespace available for qualified lookup.
    Module,
}

/// Immutable global names supplied to source name resolution.
///
/// Portable declarations take precedence over legacy execution bindings. The
/// environment contains no callable implementations or runtime values.
pub struct ResolutionEnvironment {
    name: EcoString,
    bindings: BTreeMap<EcoString, GlobalKind>,
}

impl ResolutionEnvironment {
    /// Creates a value-free namespace from static binding descriptions.
    ///
    /// # Panics
    ///
    /// Panics if the same name is assigned different namespace roles.
    #[must_use]
    pub fn new(
        name: impl Into<EcoString>,
        bindings: impl IntoIterator<Item = (EcoString, GlobalKind)>,
    ) -> Self {
        let mut names = BTreeMap::new();
        for (name, kind) in bindings {
            match names.entry(name) {
                std::collections::btree_map::Entry::Occupied(entry) => {
                    assert_eq!(*entry.get(), kind, "conflicting namespace roles");
                }
                std::collections::btree_map::Entry::Vacant(entry) => {
                    entry.insert(kind);
                }
            }
        }
        Self {
            name: name.into(),
            bindings: names,
        }
    }
    /// Returns the presentation name of the library's global namespace.
    #[must_use]
    pub fn name(&self) -> &EcoString {
        &self.name
    }

    /// Iterates global declaration names and their static namespace roles.
    pub fn bindings(&self) -> impl Iterator<Item = (&str, GlobalKind)> {
        self.bindings
            .iter()
            .map(|(name, kind)| (name.as_str(), *kind))
    }
}

impl Library {
    /// Adapts library names into a value-free resolution environment.
    ///
    /// Legacy bindings remain visible even without portable type metadata, so
    /// checking can diagnose their unavailable declaration contracts.
    #[must_use]
    pub fn resolution_environment(&self) -> ResolutionEnvironment {
        let mut bindings: BTreeMap<_, _> = self
            .global
            .scope()
            .bindings()
            .iter()
            .map(|(name, binding)| {
                let kind = match binding.read() {
                    Value::Func(_) => GlobalKind::Function,
                    Value::Type(_) => GlobalKind::Type,
                    Value::Module(_) => GlobalKind::Module,
                    _ => GlobalKind::Value,
                };
                (name.clone(), kind)
            })
            .collect();
        for (name, _) in self.type_info.types() {
            bindings.insert(name.into(), GlobalKind::Type);
        }
        for (name, _) in self.type_info.functions() {
            bindings.insert(name.into(), GlobalKind::Function);
        }
        for name in ["Int", "int", "Bool", "bool", "String", "Unit", "unit"] {
            bindings.insert(name.into(), GlobalKind::Type);
        }
        ResolutionEnvironment {
            name: self.global.name().clone(),
            bindings,
        }
    }
}
