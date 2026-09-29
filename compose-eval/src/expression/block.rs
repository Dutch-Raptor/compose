use crate::evaluated::Evaluated;
use crate::{Eval, Machine};
use compose_library::diag::SourceResult;
use compose_syntax::ast::CodeBlock;

impl Eval for CodeBlock<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let flow = vm.flow.take();
        let mut result = Evaluated::unit();

        let statements = self.statements();
        let classes: Vec<_> = self.classes().collect();
        let implementations: Vec<_> = self.implementations().collect();

        vm.in_lexical_scope(|vm| {
            for class in classes {
                super::eval_class_with_impls(class, vm, &implementations)?;
            }
            for statement in statements {
                result = statement.eval(vm)?;
                if vm.flow.is_some() {
                    break;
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
    use crate::test::assert_eval;
    use compose_library::Value;

    #[test]
    fn test_block() {
        let result = assert_eval(
            r#"
            let a = 4;
            let val = {
                let a = 3;
                a + 5;
            };
            a + val;
        "#,
        );

        assert_eq!(result, Value::Int(12));
    }

    #[test]
    fn access_outer_scope() {
        let result = assert_eval(
            r#"
            let a = 4;
            let val = {
                a + 5;
            };
            val;
        "#,
        );

        assert_eq!(result, Value::Int(9));
    }
}
