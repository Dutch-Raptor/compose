//! Runtime lookup for resolved module and associated paths.

use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::Value;
use compose_library::diag::{SourceResult, bail};
use compose_syntax::ast;
use compose_syntax::ast::AstNode;

impl Eval for ast::PathAccess<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        if let Some(evidence) = vm.dispatch_evidence(self.span()) {
            let value = vm.selected_member(&evidence, self.member().as_str(), self.span())?;
            return Ok(Evaluated::new(value, false));
        }
        if let Some(value) = vm.linked_value(self.span()) {
            return Ok(Evaluated::new(vm.specialize(value, self.span()), false));
        }
        let target_expr = self.target();
        let member = self.member();

        let target = target_expr.eval(vm)?;

        if let Value::Type(ty) = &target.value {
            if ty.scope().get(member.as_str()).is_none() {
                let candidates: Vec<_> = vm
                    .interface_witnesses
                    .iter()
                    .filter(|(_, concrete, _)| concrete == ty)
                    .filter_map(|(_, _, scope)| scope.get(member.as_str()).cloned())
                    .collect();
                if candidates.len() > 1 {
                    bail!(
                        member.span(),
                        "ambiguous interface member `{}`",
                        member.as_str()
                    );
                }
                if let Some(binding) = candidates.into_iter().next() {
                    let value = binding.read_checked(member.span(), vm.sink_mut()).clone();
                    return Ok(target.with_value(value));
                }
            }
        }

        let ctx = vm.syntax_ctx();

        let span = member.span();
        target
            .value
            .path(&member, span, &mut vm.engine.sink, &ctx)
            .map(|v| target.with_value(v))
    }
}
