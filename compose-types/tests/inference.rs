#![allow(
    clippy::panic,
    reason = "fixture shape assertions fail the test explicitly"
)]

use compose_resolve::ExprId;
use compose_syntax::{FileId, Span};
use compose_types::{Origin, OriginKind, Ty, Type, TypeResolver};

fn symbol(n: u64) -> compose_resolve::SymbolId {
    compose_resolve::SymbolId::new(n).expect("fixture symbol")
}

fn function(n: u64) -> compose_typeinfo::FunctionId {
    compose_typeinfo::FunctionId::from_symbol(symbol(n))
}

fn parameter(n: u64) -> compose_typeinfo::TypeParameterId {
    compose_typeinfo::TypeParameterId::from_symbol(symbol(n))
}

fn origin(n: u64) -> Origin {
    static FILE: std::sync::OnceLock<FileId> = std::sync::OnceLock::new();
    let file = *FILE.get_or_init(|| FileId::fake("inference.cmps"));
    let start = usize::try_from(n).expect("small fixture offset");
    Origin::new(
        ExprId::new(n),
        Span::fake(file, start..start + 1),
        OriginKind::Definition,
    )
}

#[test]
fn later_constraints_resolve_earlier_aliases() {
    let mut body = TypeResolver::new();
    let a = body.fresh(origin(1));
    let b = body.fresh(origin(2));
    body.record_expression(ExprId::new(1), a.clone());
    body.record_expression(ExprId::new(2), b.clone());
    body.equal(&a, &b, origin(3));
    body.equal(&a, &Ty::Int, origin(4));
    let result = body.finish();
    assert_eq!(result.expression_types()[&ExprId::new(1)], Type::Int);
    assert_eq!(result.expression_types()[&ExprId::new(2)], Type::Int);
    assert!(result.is_valid());
}

#[test]
fn conflict_blames_the_later_assignment_and_preserves_earlier_inference() {
    let mut body = TypeResolver::new();
    let a = body.fresh(origin(1));
    let b = body.fresh(origin(2));
    let c = body.fresh(origin(3));
    body.equal(&a, &Ty::Bool, origin(1));
    body.equal(&b, &a, origin(2));
    body.equal(&c, &Ty::Int, origin(3));
    let mut assignment = origin(4);
    assignment.kind = OriginKind::Assignment;
    assert_eq!(
        body.equal(&c, &b, assignment.clone()),
        compose_types::Outcome::Conflicting
    );
    body.record_expression(ExprId::new(3), c);
    let result = body.finish();
    assert_eq!(result.expression_types()[&ExprId::new(3)], Type::Int);
    assert!(!result.is_valid());
    let error = &result.diagnostics().as_slice()[0];
    assert_eq!(error.origin, assignment);
    assert_eq!(
        error.payload,
        compose_types::DiagnosticPayload::Mismatch {
            expected: Type::Int,
            actual: Type::Bool,
        }
    );
    assert_eq!(
        error.inference.as_ref().map(|fact| &fact.origin),
        Some(&origin(3))
    );
}

#[test]
fn a_failed_function_match_rolls_back_nested_parameter_inference() {
    let mut body = TypeResolver::new();
    let element = body.fresh(origin(1));
    let actual = Ty::function(vec![vector_type(element.clone())], Ty::Bool);
    let expected = Ty::function(vec![vector_type(Ty::Int)], Ty::Unit);
    assert_eq!(
        body.equal(&expected, &actual, origin(2)),
        compose_types::Outcome::Conflicting
    );
    assert_eq!(
        body.equal(
            &vector_type(element.clone()),
            &vector_type(Ty::Bool),
            origin(3)
        ),
        compose_types::Outcome::Satisfied
    );
    body.record_expression(ExprId::new(1), vector_type(element));
    let result = body.finish();
    assert_eq!(
        result.expression_types()[&ExprId::new(1)],
        vector_type(Type::Bool)
    );
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].path,
        vec![compose_types::TypePath::Return]
    );
}

#[test]
fn recursive_types_are_rejected_without_corrupting_later_inference() {
    let mut body = TypeResolver::new();
    let a = body.fresh(origin(1));
    let b = body.fresh(origin(2));
    body.equal(&a, &b, origin(3));
    assert_eq!(
        body.equal(&b, &vector_type(a), origin(4)),
        compose_types::Outcome::Conflicting
    );
    body.equal(&b, &Ty::Int, origin(5));
    body.record_expression(ExprId::new(2), b);
    let result = body.finish();
    assert_eq!(result.expression_types()[&ExprId::new(2)], Type::Int);
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::InfiniteType
    );
}

#[test]
fn missing_types_are_owned_by_the_earliest_definition_without_equating_distinct_holes() {
    let mut body = TypeResolver::new();
    let first = body.fresh(origin(90)); // Deliberately different from numeric ID order.
    let second = body.fresh(origin(2));
    body.equal(&second, &first, origin(3));
    let independent = body.fresh(origin(90));
    body.record_expression(ExprId::new(1), Ty::function(vec![first], independent));
    body.record_expression(ExprId::new(2), vector_type(second));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(result.diagnostics().as_slice()[0].origin, origin(90));
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::CannotInfer { holes: 2 }
    );
    assert!(result.diagnostics().as_slice()[0].inference.is_none());
    let Type::Fn(parameters, ret) = &result.expression_types()[&ExprId::new(1)] else {
        panic!("function shape lost")
    };
    let Type::Unknown(parameter) = &parameters[0].ty else {
        panic!("expected unknown")
    };
    let Type::Unknown(ret) = ret.as_ref() else {
        panic!("expected unknown")
    };
    assert_ne!(parameter, ret);
    assert_eq!(parameter.causes(), ret.causes());
    assert_eq!(
        result.expression_types()[&ExprId::new(2)],
        vector_type(parameters[0].ty.clone())
    );
}

#[test]
fn generic_references_are_fresh_but_a_bound_constructor_is_monomorphic() {
    use compose_types::{Argument, Signature};
    let mut body = TypeResolver::new();
    body.declare(
        function(1),
        Signature::new(
            vec![parameter(10)],
            vec![],
            vector_type(Ty::Param(parameter(10))),
        ),
    );
    let make = body.reference(symbol(1), &origin(1));
    body.bind_symbol(symbol(2), make.clone());
    let a = body.call(&make, &[], &origin(2));
    let b = body.call(&make, &[], &origin(3));
    body.equal(&a, &vector_type(Ty::Int), origin(4));
    assert_eq!(
        body.equal(&b, &vector_type(Ty::Bool), origin(5)),
        compose_types::Outcome::Conflicting
    );
    let independent = body.reference(symbol(1), &origin(6));
    let c = body.call(&independent, &[], &origin(7));
    body.equal(&c, &vector_type(Ty::Bool), origin(8));
    // A wrong argument cannot erase the independently known return type.
    let value = body.call(
        &Ty::function(vec![Ty::Int], Ty::Int),
        &[Argument::new(Ty::Bool, origin(9))],
        &origin(10),
    );
    body.record_expression(ExprId::new(10), value);
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 2);
    assert_eq!(
        result.binding_types()[&symbol(2)],
        Type::Fn(vec![], Box::new(vector_type(Type::Int)))
    );
    assert_eq!(
        result.expression_types()[&ExprId::new(7)],
        vector_type(Type::Bool)
    );
    assert_eq!(result.expression_types()[&ExprId::new(10)], Type::Int);
}

#[test]
fn unused_generic_bodies_are_checked_with_rigid_parameters() {
    use compose_types::Signature;
    let t = Ty::Param(parameter(20));
    let signature = Signature::new(vec![parameter(20)], vec![], vector_type(t.clone()));
    let mut good = TypeResolver::for_function(&signature);
    let element = good.fresh(origin(1));
    good.record_expression(ExprId::new(1), vector_type(element.clone()));
    assert_eq!(
        good.check_return(&vector_type(element), origin(2)),
        compose_types::Outcome::Satisfied
    );
    let result = good.finish();
    assert!(result.is_valid());
    assert_eq!(
        result.expression_types()[&ExprId::new(1)],
        vector_type(Type::Param(parameter(20)))
    );
    let mut bad = TypeResolver::for_function(&Signature::new(vec![parameter(20)], vec![], t));
    assert_eq!(
        bad.check_return(&Ty::Int, origin(3)),
        compose_types::Outcome::Conflicting
    );
    assert!(!bad.finish().is_valid());
}

#[test]
fn an_error_dependency_does_not_freeze_a_generic_result() {
    use compose_types::{Argument, Signature};
    let mut body = TypeResolver::new();
    let bad = body.call(&Ty::Int, &[], &origin(1));
    body.bind_symbol(symbol(1), bad.clone());
    body.declare(
        function(2),
        Signature::new(
            vec![parameter(10)],
            vec![compose_typeinfo::FunctionParameter::positional(Ty::Param(
                parameter(10),
            ))],
            Ty::Param(parameter(10)),
        ),
    );
    let identity = body.reference(symbol(2), &origin(2));
    let z = body.call(&identity, &[Argument::new(bad, origin(3))], &origin(4));
    body.equal(&Ty::Int, &z, origin(5));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::NotCallable
    );
    assert!(matches!(
        result.binding_types()[&symbol(1)],
        Type::Unknown(_)
    ));
    assert_eq!(result.expression_types()[&ExprId::new(4)], Type::Int);
}

#[test]
fn nested_unavailable_components_remain_inferable_in_either_constraint_order() {
    for unknown_first in [true, false] {
        let mut body = TypeResolver::new();
        let unknown = body.call(&Ty::Bool, &[], &origin(1));
        let result = body.fresh(origin(2));
        let partial = vector_type(vector_type(unknown));
        let complete = vector_type(vector_type(Ty::Int));
        let values = if unknown_first {
            [partial, complete]
        } else {
            [complete, partial]
        };
        for (i, value) in values.into_iter().enumerate() {
            body.equal(&result, &value, origin(i as u64 + 3));
        }
        body.record_expression(ExprId::new(2), result);
        let result = body.finish();
        assert_eq!(result.diagnostics().len(), 1);
        assert_eq!(
            result.expression_types()[&ExprId::new(2)],
            vector_type(vector_type(Type::Int))
        );
        assert!(matches!(
            result.expression_types()[&ExprId::new(1)],
            Type::Unknown(_)
        ));
    }
}

#[test]
fn branch_joins_use_equality_with_branch_provenance() {
    use compose_types::{Argument, Branch, Completion};
    let mut body = TypeResolver::new();
    let joined = body.if_expression(
        Argument::new(Ty::Bool, origin(1)),
        Branch::value(Ty::Int, origin(2)),
        Some(Branch::value(Ty::Bool, origin(3))),
        &origin(4),
    );
    assert!(matches!(joined, Completion::Value(_)));
    let result = body.finish();
    assert_eq!(result.expression_types()[&ExprId::new(4)], Type::Int);
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].origin.expression,
        ExprId::new(3)
    );
    assert_eq!(
        result.diagnostics().as_slice()[0].origin.kind,
        OriginKind::branch_result(
            ExprId::new(4),
            compose_types::ConditionalBranchSlot::from_index(1),
            false,
        )
    );
    assert_eq!(
        result.diagnostics().as_slice()[0]
            .inference
            .as_ref()
            .expect("branch establishment")
            .origin
            .expression,
        ExprId::new(2)
    );
}

#[test]
fn wrong_arity_reports_counts_and_retains_the_declared_return_type() {
    let mut body = TypeResolver::new();
    body.call(&Ty::function(vec![Ty::Bool], Ty::Int), &[], &origin(1));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::Arity {
            expected: 1,
            actual: 0
        }
    );
    assert_eq!(result.expression_types()[&ExprId::new(1)], Type::Int);
}

#[test]
fn blocked_components_preserve_sibling_inference_but_conflicts_rollback_dependencies() {
    for conflict in [false, true] {
        let mut body = TypeResolver::new();
        let unknown = body.call(&Ty::Int, &[], &origin(1));
        let a = body.fresh(origin(2));
        let b = body.fresh(origin(3));
        let outcome = body.equal(
            &Ty::function(vec![a.clone(), b.clone()], Ty::Unit),
            &Ty::function(
                vec![unknown, Ty::Int],
                if conflict { Ty::Bool } else { Ty::Unit },
            ),
            origin(4),
        );
        body.record_expression(ExprId::new(2), a);
        body.record_expression(ExprId::new(3), b);
        let result = body.finish();
        if conflict {
            assert_eq!(outcome, compose_types::Outcome::Conflicting);
            assert_eq!(result.diagnostics().len(), 4); // root, mismatch, two independent missing definitions
            assert!(matches!(
                result.expression_types()[&ExprId::new(3)],
                Type::Unknown(_)
            ));
        } else {
            assert_eq!(outcome, compose_types::Outcome::Blocked);
            assert_eq!(result.diagnostics().len(), 1);
            assert_eq!(result.expression_types()[&ExprId::new(3)], Type::Int);
        }
    }
}

#[test]
fn a_missing_else_requires_unit_and_returning_branches_have_no_join_type() {
    use compose_types::{Argument, Branch, Completion};
    let mut body = TypeResolver::new();
    body.if_expression(
        Argument::new(Ty::Bool, origin(1)),
        Branch::value(Ty::Int, origin(2)),
        None,
        &origin(3),
    );
    body.if_expression(
        Argument::new(Ty::Bool, origin(4)),
        Branch::value(Ty::Unit, origin(5)),
        None,
        &origin(6),
    );
    body.if_expression(
        Argument::new(Ty::Bool, origin(7)),
        Branch::returning(origin(8)),
        Some(Branch::value(Ty::Int, origin(9))),
        &origin(10),
    );
    let both = body.if_expression(
        Argument::new(Ty::Bool, origin(11)),
        Branch::returning(origin(12)),
        Some(Branch::returning(origin(13))),
        &origin(14),
    );
    body.if_expression(
        Argument::new(Ty::Bool, origin(15)),
        Branch::returning(origin(16)),
        None,
        &origin(17),
    );
    assert_eq!(both, Completion::UnreachableValue(Ty::Never));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].origin.expression,
        ExprId::new(2)
    );
    assert_eq!(
        result.diagnostics().as_slice()[0].payload,
        compose_types::DiagnosticPayload::Mismatch {
            expected: Type::Unit,
            actual: Type::Int,
        }
    );
    for id in [3, 6, 17] {
        assert_eq!(result.expression_types()[&ExprId::new(id)], Type::Unit);
    }
    assert_eq!(result.expression_types()[&ExprId::new(10)], Type::Int);
    assert_eq!(result.expression_types()[&ExprId::new(14)], Type::Never);
    assert!(result.non_completing().contains(&ExprId::new(14)));
}

#[test]
fn unknown_branches_are_isolated_and_conditions_are_checked_independently() {
    use compose_types::{Argument, Branch};
    for reverse in [false, true] {
        let mut body = TypeResolver::new();
        let unknown = body.call(&Ty::Bool, &[], &origin(1));
        let partial = Branch::value(vector_type(unknown), origin(2));
        let known = Branch::value(vector_type(Ty::Int), origin(3));
        let (then, otherwise) = if reverse {
            (known, partial)
        } else {
            (partial, known)
        };
        body.if_expression(
            Argument::new(Ty::Int, origin(4)),
            then,
            Some(otherwise),
            &origin(5),
        );
        let result = body.finish();
        assert_eq!(result.diagnostics().len(), 2);
        assert_eq!(
            result.diagnostics().as_slice()[1].origin.kind,
            OriginKind::Condition
        );
        assert_eq!(
            result.expression_types()[&ExprId::new(5)],
            vector_type(Type::Int)
        );
    }
}

#[test]
fn early_and_final_returns_obey_the_same_constraint_precedence() {
    use compose_types::Signature;
    for early in [false, true] {
        let mut body =
            TypeResolver::for_function(&Signature::new(vec![], vec![], vector_type(Ty::Bool)));
        let element = body.fresh(origin(1));
        let mut ret = origin(2);
        ret.kind = OriginKind::Return;
        if early {
            body.check_return(&vector_type(element.clone()), ret.clone());
        }
        let mut push = origin(3);
        push.kind = OriginKind::argument(compose_types::CallArgumentSlot::from_index(0));
        body.equal(&element, &Ty::Int, push.clone());
        if !early {
            body.check_return(&vector_type(element.clone()), ret.clone());
        }
        body.record_expression(ExprId::new(1), vector_type(element));
        let result = body.finish();
        assert_eq!(result.diagnostics().len(), 1);
        assert_eq!(
            result.diagnostics().as_slice()[0].origin,
            if early { push } else { ret }
        );
        assert_eq!(
            result.expression_types()[&ExprId::new(1)],
            vector_type(if early { Type::Bool } else { Type::Int })
        );
    }
}

#[test]
fn constructor_return_inference_and_cross_branch_inference_fill_blanks() {
    use compose_types::{Argument, Branch, Signature};
    let mut body =
        TypeResolver::for_function(&Signature::new(vec![], vec![], vector_type(Ty::Int)));
    body.declare(
        function(1),
        Signature::new(
            vec![parameter(10)],
            vec![],
            vector_type(Ty::Param(parameter(10))),
        ),
    );
    let constructor = body.reference(symbol(1), &origin(1));
    let vector = body.call(&constructor, &[], &origin(2));
    body.check_return(&vector, origin(3));
    let element = body.fresh(origin(4));
    body.if_expression(
        Argument::new(Ty::Bool, origin(5)),
        Branch::value(vector_type(element), origin(6)),
        Some(Branch::value(vector_type(Ty::Bool), origin(7))),
        &origin(8),
    );
    let result = body.finish();
    assert!(result.is_valid());
    assert_eq!(
        result.expression_types()[&ExprId::new(2)],
        vector_type(Type::Int)
    );
    assert_eq!(
        result.expression_types()[&ExprId::new(8)],
        vector_type(Type::Bool)
    );
}

#[test]
fn ordinary_calls_establish_types_in_order_and_keep_successful_arguments() {
    use compose_types::Argument;
    let mut body = TypeResolver::new();
    let element = body.fresh(origin(1));
    let callee = Ty::function(
        vec![vector_type(element.clone()), element, Ty::Int],
        Ty::Unit,
    );
    let vector = body.fresh(origin(2));
    body.call(
        &callee,
        &[
            Argument::new(vector_type(vector.clone()), origin(3)),
            Argument::new(Ty::Int, origin(4)),
            Argument::new(Ty::Bool, origin(5)),
        ],
        &origin(6),
    );
    body.record_expression(ExprId::new(2), vector_type(vector));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].origin.expression,
        ExprId::new(5)
    );
    assert_eq!(
        result.expression_types()[&ExprId::new(2)],
        vector_type(Type::Int)
    );
}

#[test]
fn unresolved_error_dependencies_propagate_without_annotation_cascades() {
    use compose_types::{Argument, Signature};
    let mut body = TypeResolver::new();
    let unknown = body.call(&Ty::Int, &[], &origin(1));
    body.declare(
        function(1),
        Signature::new(
            vec![parameter(2)],
            vec![compose_typeinfo::FunctionParameter::positional(Ty::Param(
                parameter(2),
            ))],
            vector_type(Ty::Param(parameter(2))),
        ),
    );
    let wrap = body.reference(symbol(1), &origin(2));
    let first = body.call(&wrap, &[Argument::new(unknown, origin(3))], &origin(4));
    let wrap = body.reference(symbol(1), &origin(5));
    body.call(&wrap, &[Argument::new(first, origin(6))], &origin(7));
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    let Type::App(_, outer) = &result.expression_types()[&ExprId::new(7)] else {
        panic!("outer shape lost")
    };
    let Type::App(_, inner) = &outer[0] else {
        panic!("inner shape lost")
    };
    let Type::Unknown(hole) = &inner[0] else {
        panic!("missing hole")
    };
    assert_eq!(hole.causes(), &[result.diagnostics().as_slice()[0].id]);
}

#[test]
fn direct_recursive_types_and_distinct_abstract_parameters_are_rejected() {
    let mut body = TypeResolver::new();
    let value = body.fresh(origin(1));
    assert_eq!(
        body.equal(
            &value,
            &Ty::function(vec![value.clone()], Ty::Unit),
            origin(2)
        ),
        compose_types::Outcome::Conflicting
    );
    body.equal(&value, &Ty::Int, origin(3));
    body.equal(
        &Ty::Param(parameter(1)),
        &Ty::Param(parameter(2)),
        origin(4),
    );
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 2);
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::InfiniteType
    );
    assert_eq!(
        result.diagnostics().as_slice()[1].payload,
        compose_types::DiagnosticPayload::Mismatch {
            expected: Type::Param(parameter(1)),
            actual: Type::Param(parameter(2)),
        }
    );
}

#[test]
fn reversing_an_alias_equality_does_not_change_diagnostic_evidence() {
    let run = |reverse| {
        let mut body = TypeResolver::new();
        let a = body.fresh(origin(1));
        let b = body.fresh(origin(2));
        if reverse {
            body.equal(&b, &a, origin(3));
        } else {
            body.equal(&a, &b, origin(3));
        }
        body.equal(&b, &Ty::Int, origin(4));
        body.equal(&b, &Ty::Bool, origin(5));
        body.finish()
            .diagnostics()
            .iter()
            .map(|error| {
                (
                    error.payload.clone(),
                    error.origin.clone(),
                    error.inference.clone(),
                    error.path.clone(),
                )
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(run(false), run(true));
}

#[test]
#[should_panic(expected = "different store")]
fn inference_variables_cannot_silently_cross_body_boundaries() {
    let mut first = TypeResolver::new();
    let foreign = first.fresh(origin(1));
    let mut second = TypeResolver::new();
    let local = second.fresh(origin(1));
    second.equal(&local, &foreign, origin(2));
}

#[test]
#[should_panic(expected = "signature must be fully declared")]
fn signatures_cannot_depend_on_body_inference() {
    let mut body = TypeResolver::new();
    let variable = body.fresh(origin(1));
    body.declare(
        function(1),
        compose_types::Signature::new(vec![], vec![], vector_type(variable)),
    );
}

#[test]
fn call_diagnostics_retain_the_evidence_for_an_inferred_callee() {
    for callee_type in [Ty::Int, Ty::function(vec![Ty::Int], Ty::Int)] {
        let mut body = TypeResolver::new();
        let callee = body.fresh(origin(1));
        body.equal(&callee, &callee_type, origin(2));
        body.call(
            &callee,
            &[compose_types::Argument::new(Ty::Bool, origin(3))],
            &origin(4),
        );
        let result = body.finish();
        assert_eq!(result.diagnostics().len(), 1);
        assert_eq!(
            result.diagnostics().as_slice()[0]
                .inference
                .as_ref()
                .map(|fact| &fact.origin),
            Some(&origin(2))
        );
    }
}

#[test]
fn rejected_function_value_leaves_its_hole_unresolved_at_the_definition() {
    let mut body = TypeResolver::new();
    let hole = body.fresh(origin(1));
    let function = Ty::function(vec![hole], Ty::Bool);
    body.bind_symbol(symbol(1), function.clone());
    body.call(
        &Ty::function(vec![Ty::function(vec![Ty::Int], Ty::Unit)], Ty::Int),
        &[compose_types::Argument::new(function, origin(2))],
        &origin(3),
    );
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 2);
    assert_eq!(
        result.diagnostics().as_slice()[0].kind(),
        compose_types::DiagnosticKind::Mismatch
    );
    assert_eq!(
        result.diagnostics().as_slice()[1].kind(),
        compose_types::DiagnosticKind::CannotInfer { holes: 1 }
    );
    assert_eq!(result.diagnostics().as_slice()[1].origin, origin(1));
    assert!(result.diagnostics().as_slice()[1].inference.is_none());
    let Type::Fn(parameters, ret) = &result.binding_types()[&symbol(1)] else {
        panic!("function structure should survive");
    };
    assert!(matches!(parameters[0].ty, Type::Unknown(_)));
    assert_eq!(**ret, Type::Bool);
    assert_eq!(result.expression_types()[&ExprId::new(3)], Type::Int);
}

#[test]
fn a_generic_apply_body_checks_without_concrete_usages() {
    use compose_types::{Argument, Signature};
    let t = Ty::Param(parameter(1));
    let u = Ty::Param(parameter(2));
    let function = Ty::function(vec![t.clone()], u.clone());
    let signature = Signature::new(
        vec![parameter(1), parameter(2)],
        vec![
            compose_typeinfo::FunctionParameter::positional(function.clone()),
            compose_typeinfo::FunctionParameter::positional(t.clone()),
        ],
        u,
    );
    let mut body = TypeResolver::for_function(&signature);
    let value = body.call(&function, &[Argument::new(t, origin(1))], &origin(2));
    body.check_return(&value, origin(3));
    let result = body.finish();
    assert!(result.is_valid());
    assert_eq!(
        result.expression_types()[&ExprId::new(2)],
        Type::Param(parameter(2))
    );
}

#[test]
fn unknown_causes_index_their_diagnostic_collection_directly() {
    let mut body = TypeResolver::new();
    let missing = body.fresh(origin(1));
    body.bind_symbol(symbol(1), missing);
    let result = body.finish();
    let Type::Unknown(unknown) = &result.binding_types()[&symbol(1)] else {
        panic!("unresolved type should be unavailable");
    };
    let [cause] = unknown.causes() else {
        panic!("one definition should have one cause");
    };
    assert_eq!(result.diagnostics()[*cause].origin, origin(1));
}

#[test]
#[should_panic(expected = "different store")]
fn diagnostic_ids_cannot_silently_cross_body_boundaries() {
    let result = || {
        let mut body = TypeResolver::new();
        body.equal(&Ty::Int, &Ty::Bool, origin(1));
        body.finish()
    };
    let first = result();
    let second = result();
    let foreign = first.diagnostics().as_slice()[0].id;
    let _ = &second.diagnostics()[foreign];
}

#[test]
fn imported_errors_keep_the_original_cause_without_body_diagnostic_cascades() {
    let mut declaration = TypeResolver::new();
    declaration.equal(&Ty::Int, &Ty::Bool, origin(1));
    let declaration = declaration.finish();
    let cause = declaration.diagnostics().as_slice()[0].id;
    let mut body = TypeResolver::new();
    let unknown = body.import_error(cause, origin(2));
    let slot = body.fresh(origin(3));
    body.equal(&slot, &unknown, origin(4));
    body.bind_symbol(symbol(1), vector_type(slot));
    let result = body.finish();
    assert!(!result.is_valid());
    assert!(result.diagnostics().is_empty());
    assert!(result.external_errors().contains(&cause));
    let Type::App(_, element) = &result.binding_types()[&symbol(1)] else {
        unreachable!()
    };
    let Type::Unknown(hole) = &element[0] else {
        unreachable!()
    };
    assert_eq!(hole.causes(), &[cause]);
}

fn vector_type<V, E>(
    element: compose_typeinfo::TypeExpr<V, E>,
) -> compose_typeinfo::TypeExpr<V, E> {
    compose_typeinfo::TypeExpr::app(<compose_library::foundations::types::VecValue as compose_library::foundations::types::NativeType>::identity(), vec![element])
}

#[test]
fn nominal_arguments_share_inference_without_equating_distinct_declarations() {
    use compose_types::Outcome;
    let pair = compose_typeinfo::TypeName::new("Pair");
    let other = compose_typeinfo::TypeName::new("Pair");
    let mut body = TypeResolver::new();
    let a = body.fresh(origin(1));
    let b = body.fresh(origin(2));
    let actual = Ty::App(pair.clone(), vec![a, b]);
    assert_eq!(
        body.equal(&Ty::App(other, vec![Ty::Int, Ty::Bool]), &actual, origin(3)),
        Outcome::Conflicting
    );
    assert_eq!(
        body.equal(
            &Ty::App(pair.clone(), vec![Ty::Int, Ty::Bool]),
            &actual,
            origin(4)
        ),
        Outcome::Satisfied
    );
    body.record_expression(ExprId::new(5), actual);
    assert_eq!(
        body.finish().expression_types()[&ExprId::new(5)],
        Type::App(pair, vec![Type::Int, Type::Bool])
    );
}
