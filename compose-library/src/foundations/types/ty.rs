//! Runtime type values and native type metadata.
//!
//! [`Type`] represents a type available to Compose code. Native definitions use
//! [`NativeType`] and [`NativeTypeData`]; source classes carry their own nominal
//! identity, fields, and member scope.

use super::func::{FuncKind, FuncType};
use compose_library::Value;
use compose_library::diag::StrResult;
use compose_library::foundations::scope::{Scope, UnBoundError, UnboundItem};
use compose_library::gc::{Trace, UntypedRef};
use compose_library::sink::Sink;
use compose_macros::{cast, ty};
use compose_syntax::Span;
use compose_typeinfo::semantic::DeclaredType;
use compose_typeinfo::{
    DefinitionKind, MethodDefinition, Receiver, TypeDefinition, TypeName, TypeParameterId,
};
use compose_utils::Static;
use ecow::{EcoString, eco_format};
use std::fmt::Display;
use std::sync::{Arc, LazyLock};

/// A runtime type value backed by stable native metadata.
#[derive(Clone, Debug)]
#[ty(cast, name = "type")]
pub struct Type(TypeData, Option<DeclaredType>);

#[derive(Clone, Debug)]
enum TypeData {
    Native(Static<NativeTypeData>),
    Class(Arc<ClassTypeData>),
}

#[derive(Debug)]
struct ClassTypeData {
    identity: TypeName,
    name: EcoString,
    fields: Vec<EcoString>,
    scope: Scope,
}

impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        if let (Some(a), Some(b)) = (&self.1, &other.1) {
            return a == b;
        }
        match (&self.0, &other.0) {
            (TypeData::Native(left), TypeData::Native(right)) => left == right,
            (TypeData::Class(left), TypeData::Class(right)) => left.identity == right.identity,
            _ => false,
        }
    }
}

impl Type {
    /// Obtain the shared runtime type value for a native implementation.
    pub fn of<T: NativeType>() -> Self {
        T::ty()
    }

    pub fn class(name: EcoString, fields: Vec<EcoString>) -> Self {
        Self::class_with_scope(name, fields, Scope::new_lexical())
    }

    pub fn class_with_scope(name: EcoString, fields: Vec<EcoString>, scope: Scope) -> Self {
        Self(
            TypeData::Class(Arc::new(ClassTypeData {
                identity: TypeName::new(name.as_str()),
                name,
                fields,
                scope,
            })),
            None,
        )
    }

    /// Attach the compiler's applied identity without deriving it from a payload.
    pub fn with_application(mut self, application: DeclaredType) -> Self {
        self.1 = Some(application);
        self
    }

    pub fn application(&self) -> Option<&DeclaredType> {
        self.1.as_ref()
    }

    pub fn class_fields(&self) -> Option<&[EcoString]> {
        match &self.0 {
            TypeData::Class(data) => Some(&data.fields),
            TypeData::Native(_) => None,
        }
    }

    /// Expose associated runtime bindings.
    pub fn scope(&self) -> &Scope {
        match &self.0 {
            TypeData::Native(data) => &data.0.scope,
            TypeData::Class(data) => &data.scope,
        }
    }

    /// Read a member while checking access at the caller's span.
    pub fn field(&self, field: &str, access_span: Span, sink: &mut Sink) -> StrResult<&Value> {
        self.scope()
            .get(field)
            .map(|b| b.read_checked(access_span, sink))
            .ok_or_else(|| eco_format!("no field or method `{}` on type `{}`", field, self))
    }

    /// Resolve an associated path and retain type context in lookup failures.
    pub fn path(
        &self,
        path: &str,
        access_span: Span,
        sink: &mut Sink,
    ) -> Result<&Value, UnBoundError> {
        self.scope()
            .try_get(path)
            .map_err(|e| e.with_item(UnboundItem::AssociatedFieldOrFunction(self.name().into())))
            .map(|b| b.read_checked(access_span, sink))
    }

    /// Return the source-visible runtime type name.
    pub fn name(&self) -> &str {
        match &self.0 {
            TypeData::Native(data) => data.0.name,
            TypeData::Class(data) => data.name.as_str(),
        }
    }
}

impl Trace for Type {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        self.scope().visit_refs(f);
    }
}

/// Runtime metadata kept separate from the portable checked declaration.
#[derive(Debug)]
pub struct NativeTypeData {
    /// Source-visible type name.
    pub name: &'static str,
    /// Display title used in generated documentation.
    pub title: &'static str,
    /// Documentation supplied by the native implementation.
    pub docs: &'static str,
    /// Lazily initialized associated functions and methods.
    pub scope: LazyLock<&'static Scope>,
}

impl Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.name())
    }
}

/// Bridge a Rust backing type to runtime metadata and a portable declaration.
pub trait NativeType {
    /// Source-visible name of the native type.
    const NAME: &'static str;
    /// Return the same nominal identity for every use of this native type.
    fn identity() -> TypeName;
    /// Number of generic arguments expected by the declaration template.
    fn parameter_count() -> usize {
        0
    }

    /// Build an annotation template; core implementations override the nominal default.
    fn type_expression(definition: &TypeDefinition) -> DeclaredType {
        use compose_typeinfo::semantic::DeclaredType as T;
        T::App(
            definition.identity.clone(),
            definition
                .parameters
                .iter()
                .copied()
                .map(T::Param)
                .collect(),
        )
    }

    /// Collect checked members, omitting explicitly runtime-only callables.
    fn definition() -> TypeDefinition {
        let parameters = (0..Self::parameter_count())
            .map(|_| TypeParameterId::fresh())
            .collect();

        let methods = Self::data()
            .scope
            .bindings()
            .iter()
            .filter_map(|(_, binding)| {
                let Value::Func(func) = binding.read() else {
                    return None;
                };
                let FuncKind::Native(data) = &func.kind else {
                    return None;
                };

                let signature = data.signature()?.clone();
                let receiver = match data.fn_type {
                    FuncType::Associated => Receiver::Associated,
                    FuncType::Method => Receiver::Shared,
                    FuncType::MethodMut => Receiver::Mutable,
                };

                Some(MethodDefinition {
                    name: data.name.into(),
                    signature,
                    receiver,
                })
            })
            .collect();

        TypeDefinition {
            identity: Self::identity(),
            parameters,
            kind: DefinitionKind::Native,
            methods,
        }
    }

    /// Wrap this implementation's shared runtime metadata.
    fn ty() -> Type {
        Type::from(Self::data())
    }

    /// Return the stable runtime metadata emitted by the type macro.
    fn data() -> &'static NativeTypeData;
}

impl From<&'static NativeTypeData> for Type {
    fn from(data: &'static NativeTypeData) -> Self {
        Self(TypeData::Native(Static(data)), None)
    }
}

cast! {
    &'static NativeTypeData,
    self => Type::from(self).into_value(),
}
