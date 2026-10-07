//! Runtime creation and initialization of local bindings.

use crate::Eval;
use crate::evaluated::Evaluated;
use crate::expression::pattern;
use crate::expression::pattern::{PatternContext, PatternMatchResult};
use crate::vm::Machine;
use compose_library::diag::{At, SourceResult, bail};
use compose_library::foundations::scope::{BindingKind, Visibility};
use compose_syntax::ast;
use compose_syntax::ast::AstNode;

impl Eval for ast::Ident<'_> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let span = self.span();
        if let Some(symbol) = vm.checked_interfaces.symbols.get(&span) {
            if let Some(application) = vm
                .frames
                .top
                .type_parameters
                .get(&compose_typeinfo::TypeParameterId::from_symbol(*symbol))
            {
                if let Some(ty) = vm.runtime_type(application) {
                    return Ok(Evaluated::new(compose_library::Value::Type(ty), false));
                }
            }
        }
        if let Some(value) = vm.linked_value(span) {
            return Ok(Evaluated::new(vm.specialize(value, span), false));
        }

        let binding = vm.frames.top.scopes.get(&self).at(span)?;

        let mutable = binding.is_mutable();

        let value = binding.read_checked(span, &mut vm.engine.sink).clone();
        Ok(Evaluated::new(vm.specialize(value, span), mutable).with_origin(binding.span()))
    }
}

impl<'a> Eval for ast::LetBinding<'a> {
    fn eval(self, vm: &mut Machine) -> SourceResult<Evaluated> {
        let has_init = self.has_initial_value();
        let init = self.initial_value();

        let binding_kind = match (self.is_mut(), has_init) {
            (true, true) => BindingKind::Mutable,
            (false, true) => BindingKind::Immutable { first_assign: None },
            (true, false) => BindingKind::UninitializedMutable,
            (false, false) => BindingKind::Uninitialized,
        };

        let visibility = if self.is_public() {
            Visibility::Public
        } else {
            Visibility::Private
        };

        let mut value = match init {
            Some(expr) => expr.eval(vm)?,
            None => Evaluated::unit(),
        };
        value.value =
            super::coerce_annotation(value.value, self.type_annotation(), self.span(), vm)?;

        // handle control flow
        if vm.flow.is_some() {
            return Ok(Evaluated::unit());
        }

        let matched = pattern::destructure_pattern(
            vm,
            self.pattern(),
            value.value,
            PatternContext::LetBinding,
            binding_kind,
            visibility,
        )?;

        match matched {
            PatternMatchResult::NotMatched(err) => bail!(err),
            PatternMatchResult::Matched => Ok(Evaluated::unit()),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::test::{Stage, analyse_code, assert_eval_value};
    use compose_library::Value;
    #[test]
    fn test_let_binding() {
        assert_eq!(assert_eval_value("let a = 3; a", "Int"), Value::Int(3));
    }
    #[test]
    fn test_let_mut_binding() {
        assert_eq!(
            assert_eval_value("let mut a = 3; a = 4; a", "Int"),
            Value::Int(4)
        );
    }
    #[test]
    fn test_read_ident() {
        assert_eq!(assert_eval_value("let a = 3; a", "Int"), Value::Int(3));
    }
    #[test]
    fn integration() {
        assert_eq!(
            assert_eval_value("let a = 3; let b = 4; let c = a + b; c * 2", "Int"),
            Value::Int(14)
        );
    }
    #[test]
    fn assign_immut_error() {
        analyse_code("let a = 3; a = 4;", Stage::Check)
            .assert_errors(&[&compose_error_codes::E0004_MUTATE_IMMUTABLE_VARIABLE]);
    }
    #[test]
    fn uninitialised_bindings_are_rejected_before_execution() {
        for source in [
            "let a;",
            "let mut a;",
            "let a:Int; a;",
            "let mut a:Int; a = 4;",
        ] {
            let result = analyse_code(source, Stage::Check);
            assert_eq!(result.reached, Stage::Check);
            assert!(
                result
                    .errors()
                    .iter()
                    .any(|d| d.message.contains("uninitialized"))
            );
            assert!(result.world.stdout().is_empty());
        }
    }
}
