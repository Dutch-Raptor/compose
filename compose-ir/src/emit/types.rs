//! Canonical translation from checked semantic types into the IR type table.

use crate::{FunctionParameter, ParameterMode, TypeId, TypeKind, TypeTable};
use compose_typeinfo::{TypeName, TypeParameterId};
use ecow::EcoString;
use std::collections::HashMap;

/// Failure to translate a type that violates the valid-program input contract.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Error {
    /// A type refers to a generic binder not registered for this emission unit.
    MissingParameter(TypeParameterId),
    /// Recovering type information reached the valid-only lowering seam.
    RecoveryType,
}

/// Program-scoped owner of IR type interning and nominal identity assignment.
///
/// Register each declaration's generic binders before lowering its signature or
/// body. Reusing one lowerer for the whole program preserves equal type IDs and
/// distinct nominal identities across every emitted function.
#[derive(Default)]
pub struct TypeLowerer {
    table: TypeTable,
    nominals: HashMap<TypeName, u64>,
    parameters: HashMap<TypeParameterId, TypeId>,
}

impl TypeLowerer {
    /// Creates an empty program-scoped type lowering session.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Registers generic binders for `owner` in declaration order and returns
    /// their IR IDs.
    ///
    /// `owner` must be the eventual zero-based [`crate::HirFunctionId`] index.
    /// Re-registering the same semantic binder returns its existing ID. `name`
    /// affects textual presentation but not binder identity.
    pub fn register_parameters(
        &mut self,
        owner: u64,
        parameters: impl IntoIterator<Item = (TypeParameterId, EcoString)>,
    ) -> Vec<TypeId> {
        parameters
            .into_iter()
            .enumerate()
            .map(|(index, (parameter, name))| {
                if let Some(existing) = self.parameters.get(&parameter) {
                    return *existing;
                }
                let ty = self.table.intern(TypeKind::Parameter {
                    owner,
                    index: u32::try_from(index).expect("one declaration cannot exceed u32 binders"),
                    name,
                });
                self.parameters.insert(parameter, ty);
                ty
            })
            .collect()
    }

    /// Lowers one finalized checked type into the program's interned type table.
    ///
    /// # Errors
    ///
    /// Returns [`Error::MissingParameter`] for an unregistered generic binder or
    /// [`Error::RecoveryType`] if invalid-program recovery escaped its seam.
    pub fn lower(&mut self, ty: &compose_types::Type) -> Result<TypeId, Error> {
        match ty {
            compose_types::Type::Int => Ok(self.table.intern(TypeKind::Int)),
            compose_types::Type::Bool => Ok(self.table.intern(TypeKind::Bool)),
            compose_types::Type::Str => Ok(self.table.intern(TypeKind::String)),
            compose_types::Type::Unit => Ok(self.table.intern(TypeKind::Unit)),
            compose_types::Type::Never => Ok(self.table.intern(TypeKind::Never)),
            compose_types::Type::Param(parameter) => self
                .parameters
                .get(parameter)
                .copied()
                .ok_or(Error::MissingParameter(*parameter)),
            compose_types::Type::App(name, arguments) => {
                let declaration = self.nominal(name);
                let arguments = arguments
                    .iter()
                    .map(|argument| self.lower(argument))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(self.table.intern(TypeKind::Nominal {
                    declaration,
                    name: name.to_string().into(),
                    arguments: arguments.into(),
                }))
            }
            compose_types::Type::Fn(parameters, result) => {
                let parameters = parameters
                    .iter()
                    .map(|parameter| {
                        let mode = lower_mode(parameter.mode);
                        Ok(FunctionParameter {
                            name: (mode == ParameterMode::OptionalNamed)
                                .then(|| parameter.name.clone())
                                .flatten()
                                .map(Into::into),
                            ty: self.lower(&parameter.ty)?,
                            mode,
                        })
                    })
                    .collect::<Result<Vec<_>, Error>>()?;
                let result = self.lower(result)?;
                Ok(self.table.intern(TypeKind::Function {
                    parameters: parameters.into(),
                    result,
                }))
            }
            compose_types::Type::Unknown(_) => Err(Error::RecoveryType),
            compose_types::Type::Var(variable) => match *variable {},
        }
    }

    /// Lowers one validated declaration type into the program's type table.
    ///
    /// # Errors
    ///
    /// Returns [`Error::MissingParameter`] for an unregistered generic binder or
    /// [`Error::RecoveryType`] if a declaration diagnostic escaped validation.
    pub fn lower_declared(&mut self, ty: &compose_types::DeclaredType) -> Result<TypeId, Error> {
        match ty {
            compose_types::DeclaredType::Int => Ok(self.table.intern(TypeKind::Int)),
            compose_types::DeclaredType::Bool => Ok(self.table.intern(TypeKind::Bool)),
            compose_types::DeclaredType::Str => Ok(self.table.intern(TypeKind::String)),
            compose_types::DeclaredType::Unit => Ok(self.table.intern(TypeKind::Unit)),
            compose_types::DeclaredType::Never => Ok(self.table.intern(TypeKind::Never)),
            compose_types::DeclaredType::Param(parameter) => self
                .parameters
                .get(parameter)
                .copied()
                .ok_or(Error::MissingParameter(*parameter)),
            compose_types::DeclaredType::App(name, arguments) => {
                let declaration = self.nominal(name);
                let arguments = arguments
                    .iter()
                    .map(|argument| self.lower_declared(argument))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(self.table.intern(TypeKind::Nominal {
                    declaration,
                    name: name.to_string().into(),
                    arguments: arguments.into(),
                }))
            }
            compose_types::DeclaredType::Fn(parameters, result) => {
                let parameters = parameters
                    .iter()
                    .map(|parameter| {
                        let mode = lower_mode(parameter.mode);
                        Ok(FunctionParameter {
                            name: (mode == ParameterMode::OptionalNamed)
                                .then(|| parameter.name.clone())
                                .flatten()
                                .map(Into::into),
                            ty: self.lower_declared(&parameter.ty)?,
                            mode,
                        })
                    })
                    .collect::<Result<Vec<_>, Error>>()?;
                let result = self.lower_declared(result)?;
                Ok(self.table.intern(TypeKind::Function {
                    parameters: parameters.into(),
                    result,
                }))
            }
            compose_types::DeclaredType::Unknown(_) => Err(Error::RecoveryType),
            compose_types::DeclaredType::Var(variable) => match *variable {},
        }
    }

    /// Borrows the type table accumulated by this session.
    #[must_use]
    pub const fn table(&self) -> &TypeTable {
        &self.table
    }

    /// Returns the IR identity of a registered semantic binder.
    #[must_use]
    pub fn parameter(&self, parameter: TypeParameterId) -> Option<TypeId> {
        self.parameters.get(&parameter).copied()
    }

    /// Finishes the session and transfers its interned type table.
    #[must_use]
    pub fn finish(self) -> TypeTable {
        self.table
    }

    fn nominal(&mut self, name: &TypeName) -> u64 {
        let next = self.nominals.len() as u64;
        *self.nominals.entry(name.clone()).or_insert(next)
    }
}

const fn lower_mode(mode: compose_typeinfo::ParameterMode) -> ParameterMode {
    match mode {
        compose_typeinfo::ParameterMode::Positional => ParameterMode::Positional,
        compose_typeinfo::ParameterMode::Variadic => ParameterMode::Variadic,
        compose_typeinfo::ParameterMode::OptionalNamed => ParameterMode::OptionalNamed,
    }
}
