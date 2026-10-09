//! The tagged runtime value passed between the evaluator and native functions.
//!
//! [`Value`] covers primitives, callables, modules, classes, collections, and
//! existential interface packages. Use [`crate::foundations::cast`] at native
//! API boundaries instead of matching variants when a typed conversion exists.

use crate::diag::{At, SourceResult, Spanned};
use compose_library::Vm;
use compose_library::diag::{StrResult, bail, error};
use compose_library::foundations::args::Args;
use compose_library::foundations::cast::FromValue;
use compose_library::foundations::iterator::IterValue;
use compose_library::foundations::scope::NativeScope;
use compose_library::foundations::types::*;
use compose_library::gc::Heap;
use compose_library::repr::Repr;
use compose_library::sink::Sink;
use compose_library::world::SyntaxContext;
use compose_macros::func;
use compose_macros::scope;
use compose_syntax::Span;
use ecow::{EcoString, eco_format};
use std::{fmt, iter};

#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    /// Existential payload and the selected interface method table.
    Interface(Box<InterfaceValue>),
    Int(i64),
    Bool(bool),
    Unit(UnitValue),
    Str(Str),
    Func(Func),
    Type(Type),
    Iterator(IterValue),
    Box(Boxed),
    Vec(VecValue),
    Range(RangeValue),
    Map(MapValue),
    Module(Module),
    Class(ClassValue),
}

#[derive(Debug, Clone, PartialEq)]
pub struct InterfaceValue {
    pub value: Value,
    pub ty: Type,
}

#[scope]
impl Value {
    #[func(runtime_only)]
    pub fn display(&self, vm: &mut dyn Vm) -> SourceResult<EcoString> {
        match self {
            Value::Interface(value) => {
                if let Some(binding) = value.ty.scope().get("display") {
                    let func = binding.read().clone().cast::<Func>().at(Span::detached())?;
                    return vm
                        .call_func(&func, Args::new(Span::detached(), [value.value.clone()]))?
                        .cast::<EcoString>()
                        .at(Span::detached());
                }
                value.value.display(vm)
            }
            Value::Str(v) => Ok(v.0.clone()),
            Value::Int(v) => Ok(eco_format!("{v}")),
            Value::Bool(v) => Ok(eco_format!("{v}")),
            Value::Unit(_) => Ok("()".into()),
            Value::Vec(v) => {
                let elements = v.heap_ref().get_unwrap(vm.heap()).to_vec();
                let mut result = EcoString::from("[");
                for (i, element) in elements.iter().enumerate() {
                    if i > 0 {
                        result.push_str(", ");
                    }
                    result.push_str(&element.display(vm)?);
                }
                result.push(']');
                Ok(result)
            }
            other => {
                let packaged = vm.coerce_interface(other.clone(), "Display", Span::detached())?;
                packaged.display(vm)
            }
        }
    }

    #[func(name = "to_string", runtime_only)]
    pub fn to_string(self, vm: &dyn Vm) -> EcoString {
        self.repr(vm)
    }

    #[func(name = "clone", runtime_only)]
    pub fn shallow_clone(self, vm: &mut dyn Vm) -> StrResult<Self> {
        Ok(match self {
            Value::Interface(v) => Value::Interface(v),
            Value::Int(v) => Value::Int(v),
            Value::Bool(v) => Value::Bool(v),
            Value::Unit(v) => Value::Unit(v),
            Value::Str(v) => Value::Str(v),
            Value::Func(v) => Value::Func(v),
            Value::Type(v) => Value::Type(v),
            Value::Iterator(v) => Value::Iterator(v.shallow_clone(vm)),
            Value::Box(v) => Value::Box(v.shallow_clone(vm)),
            Value::Vec(v) => Value::Vec(v.shallow_clone(vm)),
            Value::Range(v) => Value::Range(v),
            Value::Map(v) => Value::Map(v.shallow_clone(vm)),
            Value::Module(v) => Value::Module(v.clone()),
            Value::Class(v) => Value::Class(v.clone()),
        })
    }

    #[func(runtime_only)]
    pub fn tap(self, vm: &mut dyn Vm, side_effect: Func) -> SourceResult<Self> {
        vm.call_func(
            &side_effect,
            Args::new(side_effect.span(), iter::once(self.clone())),
        )?;
        Ok(self)
    }

    #[func(runtime_only)]
    pub fn pipe(self, vm: &mut dyn Vm, transform: Func) -> SourceResult<Self> {
        vm.call_func(&transform, Args::new(transform.span(), iter::once(self)))
    }

    #[func(runtime_only)]
    pub fn ty(&self) -> Type {
        match self {
            Value::Interface(v) => v.ty.clone(),
            Value::Int(_) => Type::of::<i64>(),
            Value::Bool(_) => Type::of::<bool>(),
            Value::Unit(_) => Type::of::<UnitValue>(),
            Value::Str(_) => Type::of::<Str>(),
            Value::Func(_) => Type::of::<Func>(),
            Value::Type(_) => Type::of::<Type>(),
            Value::Iterator(_) => Type::of::<IterValue>(),
            Value::Box(_) => Type::of::<Boxed>(),
            Value::Vec(_) => Type::of::<VecValue>(),
            Value::Range(_) => Type::of::<RangeValue>(),
            Value::Map(_) => Type::of::<MapValue>(),
            Value::Module(_) => Type::of::<Module>(),
            Value::Class(value) => value.ty(),
        }
    }
}

impl Value {
    pub fn is_box(&self) -> bool {
        matches!(self, Value::Box(_))
    }
}

impl Value {
    pub fn unit() -> Value {
        Value::Unit(UnitValue)
    }

    pub fn cast<T: FromValue>(self) -> StrResult<T> {
        T::from_value(self)
    }

    pub fn spanned(self, span: Span) -> Self {
        match self {
            Value::Func(v) => Value::Func(v.spanned(span)),
            _ => self,
        }
    }

    pub fn named(self, name: Spanned<EcoString>) -> Self {
        match self {
            Value::Func(v) => Value::Func(v.named(name)),
            Value::Interface(v) => Value::Interface(v),

            other @ (Value::Int(_)
            | Value::Bool(_)
            | Value::Unit(_)
            | Value::Str(_)
            | Value::Type(_)
            | Value::Iterator(_)
            | Value::Box(_)
            | Value::Vec(_)
            | Value::Range(_)
            | Value::Map(_)
            | Value::Module(_)) => other,
            Value::Class(value) => Value::Class(value),
        }
    }

    /// Access a field on this value (with dot syntax) `a.b`
    pub fn field(&self, field: &str, access_span: Span, sink: &mut Sink) -> StrResult<Value> {
        let field_value = match self {
            Self::Func(func) => func.field(field, access_span, sink).cloned(),
            Self::Type(ty) => ty.field(field, access_span, sink).cloned(),
            _ => Err(error!(
                "no field or method named `{}` on `{}`",
                field,
                self.ty()
            )),
        };

        if let Ok(field_value) = field_value {
            return Ok(field_value);
        }

        // Get the field from the type
        let type_field_value = self.ty().field(field, access_span, sink).cloned();
        if let Ok(type_field_value) = type_field_value {
            return Ok(type_field_value);
        }

        // Try and get the type from Value itself
        let self_field_value = Value::scope()
            .get(field)
            .map(|b| b.read_checked(access_span, sink))
            .cloned();

        match self_field_value {
            None => bail!("no field or method named `{}` on `{}`", field, self.ty()),
            Some(v) => Ok(v),
        }
    }

    pub fn index(
        &self,
        index: Value,
        target_span: Span,
        index_span: Span,
        heap: &Heap,
    ) -> SourceResult<Option<Value>> {
        match self {
            Value::Vec(arr) => arr.index(index, index_span, heap),
            _ => bail!(target_span, "cannot index into `{}`", self.ty()),
        }
    }

    /// Access an associated value of this value by path syntax `a::b`
    pub fn path(
        &self,
        path: &str,
        access_span: Span,
        sink: &mut Sink,
        ctx: &SyntaxContext,
    ) -> SourceResult<Value> {
        match self {
            Self::Type(ty) => ty.path(path, access_span, sink).cloned().at(access_span),
            Self::Func(func) => func.path(path, access_span, sink).cloned().at(access_span),
            Self::Module(module) => module.path(path, access_span, sink, ctx).cloned(),
            _ => bail!(
                access_span,
                "no associated field or method named `{}` on `{}`",
                path,
                self.ty()
            ),
        }
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Int(v) => write!(f, "{}", v),
            Value::Interface(v) => write!(f, "{}", v.value),
            Value::Bool(v) => write!(f, "{}", v),
            Value::Unit(_) => write!(f, "()"),
            Value::Str(v) => write!(f, "{}", v),
            Value::Func(v) => write!(f, "{}", v),
            Value::Type(v) => write!(f, "{}", v),
            Value::Iterator(v) => write!(f, "{:?}", v),
            Value::Box(v) => write!(f, "{}", v),
            Value::Vec(v) => write!(f, "{:?}", v),
            Value::Range(v) => write!(f, "{:?}", v),
            Value::Map(v) => write!(f, "{:?}", v),
            Value::Module(v) => write!(f, "{}", v.name()),
            Value::Class(v) => write!(f, "{} instance", v.ty().name()),
        }
    }
}

impl Repr for Value {
    fn repr(&self, vm: &dyn Vm) -> EcoString {
        match self {
            Value::Int(v) => eco_format!("{v}"),
            Value::Interface(v) => v.value.repr(vm),
            Value::Bool(v) => eco_format!("{v}"),
            Value::Unit(_) => eco_format!("()"),
            Value::Str(v) => v.repr(vm),
            Value::Func(v) => eco_format!("{v}"),
            Value::Type(v) => eco_format!("{v}"),
            Value::Iterator(v) => eco_format!("iterator({v:?})"),
            Value::Box(v) => eco_format!("{v}"),
            Value::Vec(v) => v.repr(vm),
            Value::Range(r) => r.repr(vm),
            Value::Map(m) => m.repr(vm),
            Value::Module(m) => m.name().clone(),
            Value::Class(v) => eco_format!("{} instance", v.ty().name()),
        }
    }
}

pub trait DebugRepr {
    fn debug_repr(&self, vm: &dyn Vm) -> EcoString;
}

impl DebugRepr for Value {
    fn debug_repr(&self, vm: &dyn Vm) -> EcoString {
        match self {
            Value::Str(v) => eco_format!("\"{v}\""),
            other => other.repr(vm),
        }
    }
}

impl Default for Value {
    fn default() -> Self {
        Value::Unit(UnitValue)
    }
}

/// Implements traits for primitives (Value enum variants).
macro_rules! primitive {
    (
        $ty:ty: $name:literal, $variant:ident
        $(, $other:ident$(($binding:ident))? => $out:expr)*
    ) => {
        impl compose_library::foundations::cast::Reflect for $ty {
            fn input() -> compose_library::foundations::cast::CastInfo {
                compose_library::foundations::cast::CastInfo::Type(Type::of::<Self>())
            }

            fn output() -> compose_library::foundations::cast::CastInfo {
                compose_library::foundations::cast::CastInfo::Type(Type::of::<Self>())
            }

            fn castable(value: &Value) -> bool {
                matches!(value, Value::$variant(_)
                    $(|  primitive!(@$other $(($binding))?))*)
            }
        }

        impl compose_library::foundations::cast::IntoValue for $ty {
            fn into_value(self) -> Value {
                Value::$variant(self)
            }
        }

        impl compose_library::foundations::cast::FromValue for $ty {
            fn from_value(value: Value) -> StrResult<Self> {
                match value {
                    Value::$variant(v) => Ok(v),
                    $(Value::$other$(($binding))? => Ok($out),)*
                    v => Err(<Self as compose_library::foundations::cast::Reflect>::error(&v)),
                }
            }
        }
    };

    (@$other:ident($binding:ident)) => { Value::$other(_) };
    (@$other:ident) => { Value::$other };
}

primitive!(i64: "Int", Int);
primitive!(bool: "Bool", Bool);
primitive!(Str: "Str", Str);
primitive!(Func: "Func", Func);
primitive!(Type: "Type", Type);
primitive!(UnitValue: "Unit", Unit);
primitive!(IterValue: "Iterator", Iterator);
primitive!(Boxed: "Box", Box);
primitive!(VecValue: "Vec", Vec);
primitive!(RangeValue: "Range", Range);
primitive!(MapValue: "Map", Map);
primitive!(Module: "Module", Module);
