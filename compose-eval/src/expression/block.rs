//! Lexically scoped block evaluation and tail-value handling.

use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::diag::SourceResult;
use compose_syntax::ast::{AstNode, CodeBlock};

impl Eval for CodeBlock<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let flow = vm.flow.take();
        let mut result = Evaluated::unit();

        let statements = compose_syntax::ast::code_statements(self.to_untyped());

        vm.in_lexical_scope(|vm| {
            super::define_items(self.to_untyped(), vm)?;
            for entry in statements {
                result = entry.statement.eval(vm)?;
                if vm.flow.is_some() {
                    break;
                }
                if entry.discarded {
                    result = Evaluated::unit();
                }
            }
            SourceResult::Ok(())
        })?;

        if let Some(flow) = flow {
            vm.flow = Some(flow);
        }

        Ok(result)
    }
}

#[cfg(test)]
mod tests {
    use crate::test::assert_eval_value;
    use compose_library::Value;

    #[test]
    fn test_block() {
        let result = assert_eval_value(
            r#"
            let a = 4;
            let val = {
                let a = 3;
                a + 5
            };
            a + val
        "#,
            "Int",
        );

        assert_eq!(result, Value::Int(12));
    }

    #[test]
    fn access_outer_scope() {
        let result = assert_eval_value(
            r#"
            let a = 4;
            let val = {
                a + 5
            };
            val
        "#,
            "Int",
        );

        assert_eq!(result, Value::Int(9));
    }
}
