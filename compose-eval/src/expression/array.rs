//! Evaluation of vector literals.

use crate::evaluated::{Evaluated, ValueEvaluatedExtensions};
use crate::{Eval, Machine};
use compose_library::Vm;
use compose_library::diag::SourceResult;
use compose_library::foundations::cast::IntoValue;
use compose_library::foundations::types::VecValue;
use compose_syntax::ast;

impl<'a> Eval for ast::Array<'a> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let vm = &mut vm.temp_root_guard();
        let mut inner = Vec::new();
        for element in self.elements() {
            let value = element.eval(vm)?.value;
            vm.track_tmp_root(&value);
            inner.push(value);
        }

        Ok(VecValue::from(vm.heap_mut(), inner).into_value().mutable())
    }
}
