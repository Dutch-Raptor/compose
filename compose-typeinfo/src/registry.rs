//! Validated declarations supplied by a library, independent of runtime backing.
//!
//! Add mutually dependent types, functions, and implementations to
//! [`TypeInfoBuilder`], then call its `finish` operation once. Publish the
//! resulting [`TypeInfoRegistry`] only after validation succeeds so consumers see
//! one atomic declaration environment.
use crate::semantic::DeclaredType;
use crate::{
    CallableSignature, DefinitionKind, FunctionParameterSlot, Receiver, TypeArgumentSlot,
    TypeDefinition, TypeName, TypeParameterId, TypeParameterSlot,
};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::fmt;

type NominalArities = HashMap<TypeName, usize>;

/// A library export pairing a declaration with its annotation template.
#[derive(Debug, Clone)]
pub struct RegisteredType {
    definition: TypeDefinition,
    ty: DeclaredType,
}

impl RegisteredType {
    /// The nominal shape and checked members of this export.
    #[must_use]
    pub const fn definition(&self) -> &TypeDefinition {
        &self.definition
    }

    /// The type expression produced when this export appears in an annotation.
    #[must_use]
    pub const fn ty(&self) -> &DeclaredType {
        &self.ty
    }
}

/// One location inside a declaration, from its export toward the invalid leaf.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclarationPath {
    /// The annotation template exported for a type name.
    TypeTemplate,
    /// A generic binder by declaration order.
    TypeParameter(TypeParameterSlot),
    /// A struct or variant field.
    Field(String),
    /// An enum variant.
    Variant(String),
    /// A declared method.
    Method(String),
    /// A callable parameter by declaration order.
    Parameter(FunctionParameterSlot),
    /// A callable result.
    Result,
    /// A nominal type argument.
    TypeArgument(TypeArgumentSlot),
    /// The temporary collection-literal and iteration intrinsic.
    VectorIntrinsic,
}

/// Why a library declaration could not be made safe for checker consumption.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclarationErrorKind {
    /// A bound or implementation references a non-interface type.
    InvalidInterface,
    /// Two witness templates can apply to the same concrete type.
    OverlappingImplementation,
    /// The bounded symbolic search could not establish reserved-witness coherence.
    UnverifiedCoherence,
    /// Parameter modes cannot be matched consistently.
    InvalidCallable(String),
    /// Two declarations use the same source-visible export name.
    DuplicateExport,
    /// Two exported types reuse one nominal identity.
    DuplicateTypeIdentity,
    /// A generic binder identity occurs more than once in one binder list.
    DuplicateBinder,
    /// Two generic binders have the same source-visible spelling.
    DuplicateBinderName(String),
    /// A type refers to a generic binder outside its declaration scope.
    UnboundParameter(TypeParameterId),
    /// A nominal application refers to no definition in this registry.
    UnknownType(TypeName),
    /// A nominal application supplies the wrong number of arguments.
    WrongTypeArity {
        /// Number of parameters declared by the nominal definition.
        expected: usize,
        /// Number of arguments supplied by the application.
        actual: usize,
    },
    /// Two fields in the same record or variant have the same name.
    DuplicateField(String),
    /// Two variants in the same enum have the same name.
    DuplicateVariant(String),
    /// Two methods on the same type have the same name.
    DuplicateMethod(String),
    /// An instance method has no first receiver parameter.
    MissingReceiver,
    /// An instance method's first parameter is not the registered owner type.
    ReceiverOwnerMismatch,
    /// A type export's annotation template does not describe its definition.
    TypeTemplateMismatch,
    /// The configured Vec intrinsic does not identify a registered nominal type.
    InvalidVectorIntrinsic,
}

/// A structured, source-independent declaration failure.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeclarationError {
    /// Source-visible export containing the failure.
    pub export: String,
    /// Structural route from the export to the invalid declaration part.
    pub path: Vec<DeclarationPath>,
    /// Machine-readable reason for rejection.
    pub kind: DeclarationErrorKind,
}

impl fmt::Display for DeclarationError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "invalid declaration `{}`", self.export)?;
        for part in &self.path {
            match part {
                DeclarationPath::TypeTemplate => f.write_str(" type template")?,
                DeclarationPath::TypeParameter(index) => write!(f, " type parameter {index}")?,
                DeclarationPath::Field(name) => write!(f, " field `{name}`")?,
                DeclarationPath::Variant(name) => write!(f, " variant `{name}`")?,
                DeclarationPath::Method(name) => write!(f, " method `{name}`")?,
                DeclarationPath::Parameter(index) => write!(f, " parameter {index}")?,
                DeclarationPath::Result => f.write_str(" result")?,
                DeclarationPath::TypeArgument(index) => write!(f, " type argument {index}")?,
                DeclarationPath::VectorIntrinsic => f.write_str(" Vec intrinsic")?,
            }
        }
        f.write_str(": ")?;
        match &self.kind {
            DeclarationErrorKind::InvalidInterface => f.write_str("expected an interface"),
            DeclarationErrorKind::OverlappingImplementation => {
                f.write_str("overlapping interface implementation")
            }
            DeclarationErrorKind::UnverifiedCoherence => f.write_str("coherence could not be established: reserved-witness analysis exhausted its supported search"),
            DeclarationErrorKind::InvalidCallable(message) => f.write_str(message),
            DeclarationErrorKind::DuplicateExport => f.write_str("duplicate export"),
            DeclarationErrorKind::DuplicateTypeIdentity => {
                f.write_str("nominal identity is already exported")
            }
            DeclarationErrorKind::DuplicateBinder => f.write_str("duplicate generic binder"),
            DeclarationErrorKind::DuplicateBinderName(name) => {
                write!(f, "duplicate generic binder name `{name}`")
            }
            DeclarationErrorKind::UnboundParameter(parameter) => {
                write!(f, "generic parameter {parameter:?} is not in scope")
            }
            DeclarationErrorKind::UnknownType(identity) => {
                write!(f, "unknown nominal type `{identity}`")
            }
            DeclarationErrorKind::WrongTypeArity { expected, actual } => {
                write!(f, "expected {expected} type arguments, found {actual}")
            }
            DeclarationErrorKind::DuplicateField(name) => write!(f, "duplicate field `{name}`"),
            DeclarationErrorKind::DuplicateVariant(name) => {
                write!(f, "duplicate variant `{name}`")
            }
            DeclarationErrorKind::DuplicateMethod(name) => {
                write!(f, "duplicate method `{name}`")
            }
            DeclarationErrorKind::MissingReceiver => f.write_str("instance method has no receiver"),
            DeclarationErrorKind::ReceiverOwnerMismatch => {
                f.write_str("receiver does not have the enclosing type")
            }
            DeclarationErrorKind::TypeTemplateMismatch => {
                f.write_str("annotation template does not describe this type")
            }
            DeclarationErrorKind::InvalidVectorIntrinsic => {
                f.write_str("Vec intrinsic is not a registered unary nominal type")
            }
        }
    }
}

impl std::error::Error for DeclarationError {}

#[derive(Debug, Clone)]
struct TypeDraft {
    name: String,
    definition: TypeDefinition,
    ty: DeclaredType,
}

#[derive(Debug, Clone)]
struct FunctionDraft {
    name: String,
    signature: CallableSignature,
}

/// Collect declarations in any order, then validate and link them atomically.
#[derive(Debug, Clone, Default)]
pub struct TypeInfoBuilder {
    types: Vec<TypeDraft>,
    functions: Vec<FunctionDraft>,
    vector: Option<TypeName>,
    implementations: Vec<crate::InterfaceImplementation>,
}

impl TypeInfoBuilder {
    /// Start an empty declaration set.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            types: Vec::new(),
            functions: Vec::new(),
            vector: None,
            implementations: Vec::new(),
        }
    }

    /// Add a type draft. Validation is deferred so recursive declarations are possible.
    pub fn add_type(
        &mut self,
        name: impl Into<String>,
        definition: TypeDefinition,
        ty: DeclaredType,
    ) {
        self.types.push(TypeDraft {
            name: name.into(),
            definition,
            ty,
        });
    }

    /// Add a free-function draft.
    pub fn add_function(&mut self, name: impl Into<String>, signature: CallableSignature) {
        self.functions.push(FunctionDraft {
            name: name.into(),
            signature,
        });
    }

    /// Select the temporary nominal Vec identity used by literals and `for`.
    pub fn set_vector(&mut self, identity: TypeName) {
        self.vector = Some(identity);
    }

    /// Add a library-owned interface witness template.
    pub fn add_implementation(&mut self, implementation: crate::InterfaceImplementation) {
        self.implementations.push(implementation);
    }

    /// Validate the complete graph and expose it through an immutable registry.
    ///
    /// # Errors
    ///
    /// Returns every declaration error found after names and identities have been
    /// indexed. No partial registry is produced.
    pub fn finish(self) -> Result<TypeInfoRegistry, Vec<DeclarationError>> {
        let mut errors = Vec::new();
        let nominal_arities = self.index_declarations(&mut errors);

        self.validate_declarations(&nominal_arities, &mut errors);
        self.validate_implementations(&nominal_arities, &mut errors);
        self.validate_vector(&nominal_arities, &mut errors);

        if errors.is_empty() {
            Ok(self.into_registry())
        } else {
            Err(errors)
        }
    }

    /// Index names and nominal identities before validating references, allowing
    /// declarations to refer to definitions that appear later in the builder.
    fn index_declarations(&self, errors: &mut Vec<DeclarationError>) -> NominalArities {
        let mut exports = BTreeSet::new();
        let mut nominal_arities = HashMap::new();

        for draft in &self.types {
            if !exports.insert(draft.name.clone()) {
                errors.push(error(&draft.name, DeclarationErrorKind::DuplicateExport));
            }
            if nominal_arities
                .insert(
                    draft.definition.identity.clone(),
                    draft.definition.parameters.len(),
                )
                .is_some()
            {
                errors.push(error(
                    &draft.name,
                    DeclarationErrorKind::DuplicateTypeIdentity,
                ));
            }
        }
        for draft in &self.functions {
            if !exports.insert(draft.name.clone()) {
                errors.push(error(&draft.name, DeclarationErrorKind::DuplicateExport));
            }
        }

        nominal_arities
    }

    fn validate_declarations(
        &self,
        nominal_arities: &NominalArities,
        errors: &mut Vec<DeclarationError>,
    ) {
        for draft in &self.types {
            validate_type_draft(draft, nominal_arities, errors);
        }
        for draft in &self.functions {
            validate_signature(
                &draft.name,
                &draft.signature,
                &HashSet::new(),
                nominal_arities,
                &mut Vec::new(),
                errors,
            );
        }
    }

    fn validate_implementations(
        &self,
        nominal_arities: &NominalArities,
        errors: &mut Vec<DeclarationError>,
    ) {
        let interfaces: HashSet<_> = self
            .types
            .iter()
            .filter(|draft| matches!(draft.definition.kind, DefinitionKind::Interface))
            .map(|draft| draft.definition.identity.clone())
            .collect();
        for (index, implementation) in self.implementations.iter().enumerate() {
            self.validate_implementation(
                index,
                implementation,
                &interfaces,
                nominal_arities,
                errors,
            );
        }
        self.validate_reserved_witnesses(errors);
    }

    fn validate_implementation(
        &self,
        index: usize,
        implementation: &crate::InterfaceImplementation,
        interfaces: &HashSet<TypeName>,
        nominal_arities: &NominalArities,
        errors: &mut Vec<DeclarationError>,
    ) {
        let export = implementation.interface.to_string();
        if !matches!(&implementation.interface, DeclaredType::App(name, _) if interfaces.contains(name))
        {
            errors.push(error(&export, DeclarationErrorKind::InvalidInterface));
        }
        let mut scope = HashSet::new();
        collect_parameters(&implementation.target, &mut scope);
        collect_parameters(&implementation.interface, &mut scope);
        validate_type(
            &export,
            &implementation.interface,
            &scope,
            nominal_arities,
            &mut Vec::new(),
            errors,
        );
        validate_type(
            &export,
            &implementation.target,
            &scope,
            nominal_arities,
            &mut Vec::new(),
            errors,
        );
        for (ty, interface, _) in &implementation.bounds {
            validate_type(
                &export,
                ty,
                &scope,
                nominal_arities,
                &mut Vec::new(),
                errors,
            );
            validate_type(
                &export,
                interface,
                &scope,
                nominal_arities,
                &mut Vec::new(),
                errors,
            );
            if !matches!(interface, DeclaredType::App(name, _) if interfaces.contains(name)) {
                errors.push(error(&export, DeclarationErrorKind::InvalidInterface));
            }
        }
        if self.implementations[..index]
            .iter()
            .any(|other| crate::coherence::implementations_overlap(other, implementation))
        {
            errors.push(error(
                &export,
                DeclarationErrorKind::OverlappingImplementation,
            ));
        }
    }

    fn validate_reserved_witnesses(&self, errors: &mut Vec<DeclarationError>) {
        let templates = self
            .types
            .iter()
            .filter(|t| matches!(t.definition.kind, DefinitionKind::Interface))
            .map(|t| t.ty.clone());
        for conflict in crate::coherence::reserved_conflicts(templates, &self.implementations) {
            let (interface, kind) = match conflict {
                crate::coherence::ReservedConflict::Proven(ty) => {
                    (ty, DeclarationErrorKind::OverlappingImplementation)
                }
                crate::coherence::ReservedConflict::Unverified(ty) => {
                    (ty, DeclarationErrorKind::UnverifiedCoherence)
                }
            };
            errors.push(error(&interface.to_string(), kind));
        }
    }

    fn validate_vector(
        &self,
        nominal_arities: &NominalArities,
        errors: &mut Vec<DeclarationError>,
    ) {
        if let Some(vector) = self
            .vector
            .as_ref()
            .filter(|vector| nominal_arities.get(*vector) != Some(&1))
        {
            errors.push(DeclarationError {
                export: vector.to_string(),
                path: vec![DeclarationPath::VectorIntrinsic],
                kind: DeclarationErrorKind::InvalidVectorIntrinsic,
            });
        }
    }

    fn into_registry(self) -> TypeInfoRegistry {
        TypeInfoRegistry {
            types: self
                .types
                .into_iter()
                .map(|draft| {
                    (
                        draft.name,
                        RegisteredType {
                            definition: draft.definition,
                            ty: draft.ty,
                        },
                    )
                })
                .collect(),
            functions: self
                .functions
                .into_iter()
                .map(|draft| (draft.name, draft.signature))
                .collect(),
            vector: self.vector,
            implementations: self.implementations,
        }
    }
}

/// Collects the rigid binders mentioned by an implementation head. Bounds may
/// only use parameters introduced by the target or applied interface.
fn collect_parameters(ty: &DeclaredType, parameters: &mut HashSet<TypeParameterId>) {
    match ty {
        DeclaredType::Param(id) => {
            parameters.insert(*id);
        }
        DeclaredType::App(_, arguments) => {
            for argument in arguments {
                collect_parameters(argument, parameters);
            }
        }
        _ => {}
    }
}

/// The checked surface supplied by a World's replaceable library.
///
/// Instances can only be produced by validating a complete [`TypeInfoBuilder`].
#[derive(Debug, Clone, Default)]
pub struct TypeInfoRegistry {
    types: BTreeMap<String, RegisteredType>,
    functions: BTreeMap<String, CallableSignature>,
    vector: Option<TypeName>,
    implementations: Vec<crate::InterfaceImplementation>,
}

impl TypeInfoRegistry {
    /// Create a builder pre-populated from this valid registry.
    #[must_use]
    pub fn to_builder(&self) -> TypeInfoBuilder {
        TypeInfoBuilder {
            types: self
                .types
                .iter()
                .map(|(name, registered)| TypeDraft {
                    name: name.clone(),
                    definition: registered.definition.clone(),
                    ty: registered.ty.clone(),
                })
                .collect(),
            functions: self
                .functions
                .iter()
                .map(|(name, signature)| FunctionDraft {
                    name: name.clone(),
                    signature: signature.clone(),
                })
                .collect(),
            vector: self.vector.clone(),
            implementations: self.implementations.clone(),
        }
    }

    /// Type exports in deterministic source-name order.
    pub fn types(&self) -> impl Iterator<Item = (&str, &RegisteredType)> {
        self.types
            .iter()
            .map(|(name, registered)| (name.as_str(), registered))
    }

    /// Free-function exports in deterministic source-name order.
    pub fn functions(&self) -> impl Iterator<Item = (&str, &CallableSignature)> {
        self.functions
            .iter()
            .map(|(name, signature)| (name.as_str(), signature))
    }

    /// Look up one type export.
    #[must_use]
    pub fn type_by_name(&self, name: &str) -> Option<&RegisteredType> {
        self.types.get(name)
    }

    /// Look up one free-function export.
    #[must_use]
    pub fn function(&self, name: &str) -> Option<&CallableSignature> {
        self.functions.get(name)
    }

    /// Temporary identity used for Vec literals and Vec-only iteration.
    #[must_use]
    pub const fn vector(&self) -> Option<&TypeName> {
        self.vector.as_ref()
    }

    /// Library-owned coherent witness templates.
    #[must_use]
    pub fn implementations(&self) -> &[crate::InterfaceImplementation] {
        &self.implementations
    }

    /// Atomically add an interface implementation and return its registry identity.
    ///
    /// # Errors
    ///
    /// Returns all errors in the combined declaration graph. On failure, this
    /// registry is unchanged and no implementation identity is published.
    pub fn register_implementation(
        &mut self,
        implementation: crate::InterfaceImplementation,
    ) -> Result<crate::ImplementationId, Vec<DeclarationError>> {
        let id = crate::ImplementationId::from_index(self.implementations.len());
        let mut builder = self.to_builder();
        builder.add_implementation(implementation);
        *self = builder.finish()?;
        Ok(id)
    }

    /// Atomically add a type to an existing valid registry.
    ///
    /// # Errors
    ///
    /// Returns all errors in the combined declaration graph. On failure, this
    /// registry is unchanged.
    pub fn register_type(
        &mut self,
        name: impl Into<String>,
        definition: TypeDefinition,
        ty: DeclaredType,
    ) -> Result<(), Vec<DeclarationError>> {
        let mut builder = self.to_builder();
        builder.add_type(name, definition, ty);
        *self = builder.finish()?;
        Ok(())
    }

    /// Atomically add a free function to an existing valid registry.
    ///
    /// # Errors
    ///
    /// Returns all errors in the combined declaration graph. On failure, this
    /// registry is unchanged.
    pub fn register_function(
        &mut self,
        name: impl Into<String>,
        signature: CallableSignature,
    ) -> Result<(), Vec<DeclarationError>> {
        let mut builder = self.to_builder();
        builder.add_function(name, signature);
        *self = builder.finish()?;
        Ok(())
    }
}

fn error(export: &str, kind: DeclarationErrorKind) -> DeclarationError {
    DeclarationError {
        export: export.into(),
        path: Vec::new(),
        kind,
    }
}

fn validate_type_draft(
    draft: &TypeDraft,
    nominal_arities: &NominalArities,
    errors: &mut Vec<DeclarationError>,
) {
    let owner_scope = validate_binder_ids(&draft.name, &draft.definition.parameters, &[], errors);

    let template_ok = match &draft.ty {
        DeclaredType::App(identity, arguments) => {
            identity == &draft.definition.identity
                && arguments.len() == draft.definition.parameters.len()
                && arguments
                    .iter()
                    .zip(&draft.definition.parameters)
                    .all(|(argument, parameter)| {
                        matches!(argument, DeclaredType::Param(id) if id == parameter)
                    })
        }
        DeclaredType::Int | DeclaredType::Bool | DeclaredType::Str | DeclaredType::Unit => {
            draft.definition.parameters.is_empty()
                && matches!(draft.definition.kind, DefinitionKind::Native)
        }
        _ => false,
    };
    if !template_ok {
        errors.push(DeclarationError {
            export: draft.name.clone(),
            path: vec![DeclarationPath::TypeTemplate],
            kind: DeclarationErrorKind::TypeTemplateMismatch,
        });
    }
    validate_type(
        &draft.name,
        &draft.ty,
        &owner_scope,
        nominal_arities,
        &mut vec![DeclarationPath::TypeTemplate],
        errors,
    );

    match &draft.definition.kind {
        DefinitionKind::Native | DefinitionKind::Interface => {}
        DefinitionKind::Struct(fields) => validate_fields(
            &draft.name,
            fields,
            &owner_scope,
            nominal_arities,
            &mut Vec::new(),
            errors,
        ),
        DefinitionKind::Enum(variants) => {
            let mut names = BTreeSet::new();
            for variant in variants {
                let mut path = vec![DeclarationPath::Variant(variant.name.clone())];
                if !names.insert(&variant.name) {
                    errors.push(DeclarationError {
                        export: draft.name.clone(),
                        path: path.clone(),
                        kind: DeclarationErrorKind::DuplicateVariant(variant.name.clone()),
                    });
                }
                validate_fields(
                    &draft.name,
                    &variant.fields,
                    &owner_scope,
                    nominal_arities,
                    &mut path,
                    errors,
                );
            }
        }
    }

    let mut methods = BTreeSet::new();
    for method in &draft.definition.methods {
        let mut path = vec![DeclarationPath::Method(method.name.clone())];
        if !methods.insert(&method.name) {
            errors.push(DeclarationError {
                export: draft.name.clone(),
                path: path.clone(),
                kind: DeclarationErrorKind::DuplicateMethod(method.name.clone()),
            });
        }
        validate_signature(
            &draft.name,
            &method.signature,
            &HashSet::new(),
            nominal_arities,
            &mut path,
            errors,
        );
        validate_receiver(draft, method.receiver, &method.signature, &path, errors);
    }
}

fn validate_fields(
    export: &str,
    fields: &[crate::FieldDefinition],
    scope: &HashSet<TypeParameterId>,
    nominal_arities: &NominalArities,
    path: &mut Vec<DeclarationPath>,
    errors: &mut Vec<DeclarationError>,
) {
    let mut names = BTreeSet::new();
    for field in fields {
        path.push(DeclarationPath::Field(field.name.clone()));
        if !names.insert(&field.name) {
            errors.push(DeclarationError {
                export: export.into(),
                path: path.clone(),
                kind: DeclarationErrorKind::DuplicateField(field.name.clone()),
            });
        }
        validate_type(export, &field.ty, scope, nominal_arities, path, errors);
        path.pop();
    }
}

fn validate_signature(
    export: &str,
    signature: &CallableSignature,
    enclosing: &HashSet<TypeParameterId>,
    nominal_arities: &NominalArities,
    path: &mut Vec<DeclarationPath>,
    errors: &mut Vec<DeclarationError>,
) {
    if let Err(message) = crate::semantic::validate_parameters(&signature.parameters) {
        errors.push(error(
            export,
            DeclarationErrorKind::InvalidCallable(message),
        ));
    }
    let ids: Vec<_> = signature
        .type_parameters
        .iter()
        .map(|parameter| parameter.id)
        .collect();
    let mut scope = enclosing.clone();
    scope.extend(validate_binder_ids(export, &ids, path, errors));
    let mut names = BTreeSet::new();
    for (index, parameter) in signature.type_parameters.iter().enumerate() {
        if !names.insert(&parameter.name) {
            let mut parameter_path = path.clone();
            parameter_path.push(DeclarationPath::TypeParameter(
                TypeParameterSlot::from_index(index),
            ));
            errors.push(DeclarationError {
                export: export.into(),
                path: parameter_path,
                kind: DeclarationErrorKind::DuplicateBinderName(parameter.name.clone()),
            });
        }
    }
    for (index, parameter) in signature.parameters.iter().enumerate() {
        path.push(DeclarationPath::Parameter(
            FunctionParameterSlot::from_index(index),
        ));
        validate_type(export, &parameter.ty, &scope, nominal_arities, path, errors);
        path.pop();
    }
    for (ty, interface, _) in &signature.bounds {
        validate_type(export, ty, &scope, nominal_arities, path, errors);
        validate_type(export, interface, &scope, nominal_arities, path, errors);
    }
    path.push(DeclarationPath::Result);
    validate_type(
        export,
        &signature.result,
        &scope,
        nominal_arities,
        path,
        errors,
    );
    path.pop();
}

fn validate_binder_ids(
    export: &str,
    ids: &[TypeParameterId],
    path: &[DeclarationPath],
    errors: &mut Vec<DeclarationError>,
) -> HashSet<TypeParameterId> {
    let mut scope = HashSet::new();
    for (index, id) in ids.iter().copied().enumerate() {
        if !scope.insert(id) {
            let mut binder_path = path.to_vec();
            binder_path.push(DeclarationPath::TypeParameter(
                TypeParameterSlot::from_index(index),
            ));
            errors.push(DeclarationError {
                export: export.into(),
                path: binder_path,
                kind: DeclarationErrorKind::DuplicateBinder,
            });
        }
    }
    scope
}

fn validate_type(
    export: &str,
    ty: &DeclaredType,
    scope: &HashSet<TypeParameterId>,
    nominal_arities: &NominalArities,
    path: &mut Vec<DeclarationPath>,
    errors: &mut Vec<DeclarationError>,
) {
    match ty {
        // Associated members are not part of native metadata yet; their components still
        // follow the ordinary binder and arity rules.
        DeclaredType::Projection(projection) => {
            for component in projection.components() {
                validate_type(export, component, scope, nominal_arities, path, errors);
            }
        }
        DeclaredType::Int
        | DeclaredType::Bool
        | DeclaredType::Str
        | DeclaredType::Unit
        | DeclaredType::Never => {}
        DeclaredType::Param(parameter) => {
            if !scope.contains(parameter) {
                errors.push(DeclarationError {
                    export: export.into(),
                    path: path.clone(),
                    kind: DeclarationErrorKind::UnboundParameter(*parameter),
                });
            }
        }
        DeclaredType::App(identity, arguments) => {
            match nominal_arities.get(identity) {
                None => errors.push(DeclarationError {
                    export: export.into(),
                    path: path.clone(),
                    kind: DeclarationErrorKind::UnknownType(identity.clone()),
                }),
                Some(expected) if *expected != arguments.len() => {
                    errors.push(DeclarationError {
                        export: export.into(),
                        path: path.clone(),
                        kind: DeclarationErrorKind::WrongTypeArity {
                            expected: *expected,
                            actual: arguments.len(),
                        },
                    });
                }
                Some(_) => {}
            }
            for (index, argument) in arguments.iter().enumerate() {
                path.push(DeclarationPath::TypeArgument(TypeArgumentSlot::from_index(
                    index,
                )));
                validate_type(export, argument, scope, nominal_arities, path, errors);
                path.pop();
            }
        }
        DeclaredType::Fn(parameters, result) => {
            if let Err(message) = crate::semantic::validate_parameters(parameters) {
                errors.push(error(
                    export,
                    DeclarationErrorKind::InvalidCallable(message),
                ));
            }
            for (index, parameter) in parameters.iter().enumerate() {
                path.push(DeclarationPath::Parameter(
                    FunctionParameterSlot::from_index(index),
                ));
                validate_type(export, &parameter.ty, scope, nominal_arities, path, errors);
                path.pop();
            }
            path.push(DeclarationPath::Result);
            validate_type(export, result, scope, nominal_arities, path, errors);
            path.pop();
        }
        DeclaredType::Unknown(_) | DeclaredType::Var(_) => {
            unreachable!("DeclaredType has uninhabited variable and error leaves")
        }
    }
}

fn validate_receiver(
    draft: &TypeDraft,
    receiver: Receiver,
    signature: &CallableSignature,
    path: &[DeclarationPath],
    errors: &mut Vec<DeclarationError>,
) {
    if receiver == Receiver::Associated {
        return;
    }
    let Some(first) = signature.parameters.first() else {
        errors.push(DeclarationError {
            export: draft.name.clone(),
            path: path.to_vec(),
            kind: DeclarationErrorKind::MissingReceiver,
        });
        return;
    };
    if !receiver_matches(draft, signature, &first.ty) {
        let mut receiver_path = path.to_vec();
        receiver_path.push(DeclarationPath::Parameter(
            FunctionParameterSlot::from_index(0),
        ));
        errors.push(DeclarationError {
            export: draft.name.clone(),
            path: receiver_path,
            kind: DeclarationErrorKind::ReceiverOwnerMismatch,
        });
    }
}

fn receiver_matches(
    draft: &TypeDraft,
    signature: &CallableSignature,
    receiver: &DeclaredType,
) -> bool {
    let receiver_is_bounded_self = matches!(draft.definition.kind, DefinitionKind::Interface)
        && signature.bounds.iter().any(|(target, interface, _)| {
            target == receiver
                && matches!(
                    interface,
                    DeclaredType::App(identity, _) if identity == &draft.definition.identity
                )
        });
    if receiver_is_bounded_self {
        return true;
    }

    match (&draft.ty, receiver) {
        (DeclaredType::Int, DeclaredType::Int)
        | (DeclaredType::Bool, DeclaredType::Bool)
        | (DeclaredType::Str, DeclaredType::Str)
        | (DeclaredType::Unit, DeclaredType::Unit) => true,
        (
            DeclaredType::App(owner_identity, owner_arguments),
            DeclaredType::App(receiver_identity, receiver_arguments),
        ) => {
            let binders: HashSet<_> = signature
                .type_parameters
                .iter()
                .map(|parameter| parameter.id)
                .collect();
            let receiver_parameters: Option<HashSet<_>> = receiver_arguments
                .iter()
                .map(|argument| match argument {
                    DeclaredType::Param(parameter) if binders.contains(parameter) => {
                        Some(*parameter)
                    }
                    _ => None,
                })
                .collect();
            owner_identity == receiver_identity
                && owner_arguments.len() == receiver_arguments.len()
                && receiver_parameters
                    .is_some_and(|parameters| parameters.len() == receiver_arguments.len())
        }
        _ => false,
    }
}
