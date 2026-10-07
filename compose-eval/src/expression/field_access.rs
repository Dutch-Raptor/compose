//! Field reads and field-backed assignment targets.

use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::diag::{At, SourceResult};
use compose_syntax::ast;
use compose_syntax::ast::AstNode;

impl Eval for ast::FieldAccess<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let target = self.target().eval(vm)?;
        let field = self.field();
        let field_span = field.span();

        if let compose_library::Value::Class(class) = &target.value {
            let Some(value) = class.field(&vm.heap, field.as_str()).cloned() else {
                return Err(format!("unknown field `{}`", field.as_str())).at(field_span);
            };
            return Ok(target.with_value(value));
        }

        target
            .value
            .field(&field, field_span, vm.sink_mut())
            .at(field_span)
            .map(|v| target.with_value(v))
    }
}
