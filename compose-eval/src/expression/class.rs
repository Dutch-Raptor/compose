use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::Value;
use compose_library::diag::{At, SourceResult, bail};
use compose_library::foundations::scope::{BindingKind, Visibility};
use compose_library::foundations::types::{ClassValue, Type};
use compose_syntax::ast::{AstNode, ClassDecl, ClassLiteral};
use ecow::EcoString;
use std::collections::HashMap;

impl Eval for ClassDecl<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let name = self.name();
        let fields = self
            .fields()
            .map(|field| field.name().get().clone())
            .collect();
        let ty = Type::class(name.get().clone(), fields);
        vm.define(
            name,
            Value::Type(ty),
            BindingKind::Constant,
            Visibility::Private,
        )?;
        Ok(Evaluated::unit())
    }
}

impl Eval for ClassLiteral<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let ty = self
            .target()
            .eval(vm)?
            .value
            .cast::<Type>()
            .at(self.target().span())?;
        let Some(declared_fields) = ty.class_fields() else {
            bail!(self.target().span(), "class literal requires a class type")
        };
        let declared_fields = declared_fields.to_vec();
        let mut fields: HashMap<EcoString, Value> = HashMap::new();
        let vm = &mut vm.temp_root_guard();

        for field in self.fields() {
            let name = field.name().get().clone();
            let value = field.value().eval(vm)?.value;
            vm.track_tmp_root(&value);
            if !declared_fields.contains(&name) {
                bail!(field.name().span(), "unknown field `{name}`")
            }
            if fields.insert(name.clone(), value).is_some() {
                bail!(field.name().span(), "duplicate field `{name}`")
            }
        }

        for name in &declared_fields {
            if !fields.contains_key(name) {
                bail!(self.span(), "missing field `{name}` in class literal")
            }
        }

        Ok(Evaluated::mutable(Value::Class(ClassValue::new(
            &mut vm.heap,
            ty,
            fields,
        ))))
    }
}
