mod support;

use compose_types::{DiagnosticPayload, OriginKind, Ty, Type, TypeResolver};
use support::{Fixture, only_diagnostic};

#[test]
fn structured_mismatch_renders_with_primary_and_supporting_source_labels() {
    let fixture = Fixture::new(concat!(
        "let mut v = [[constructor:Vec::new()]];\n",
        "v.push([[integer:4]]);\n",
        "v.push([[boolean:true]]);\n",
    ));
    let mut body = TypeResolver::new();
    let element = body.fresh(fixture.origin("constructor", OriginKind::Definition));
    body.equal(
        &element,
        &Ty::Int,
        fixture.origin("integer", OriginKind::Argument { index: 0 }),
    );
    body.equal(
        &element,
        &Ty::Bool,
        fixture.origin("boolean", OriginKind::Argument { index: 0 }),
    );

    let result = body.finish();
    assert_eq!(
        result.diagnostics.as_slice()[0].payload,
        DiagnosticPayload::Mismatch {
            expected: Type::Int,
            actual: Type::Bool,
        }
    );
    let diagnostic = only_diagnostic(&result);
    fixture.assert_labels(&diagnostic, "boolean", &["integer"]);
    let rendered = fixture.render(diagnostic);
    assert!(rendered.contains("expected Int, found Bool"), "{rendered}");
    assert!(rendered.contains("v.push(true)"), "{rendered}");
    assert!(rendered.contains("v.push(4)"), "{rendered}");
}

#[test]
fn unresolved_aliases_request_one_annotation_at_their_definition() {
    let fixture = Fixture::new(concat!(
        "let a = [[constructor:Vec::new()]];\n",
        "let b = [[alias:a]];\n",
    ));
    let mut body = TypeResolver::new();
    let element = body.fresh(fixture.origin("constructor", OriginKind::Definition));
    let alias = body.fresh(fixture.origin("alias", OriginKind::Definition));
    body.equal(
        &alias,
        &element,
        fixture.origin("alias", OriginKind::Assignment),
    );

    let diagnostic = only_diagnostic(&body.finish());
    fixture.assert_labels(&diagnostic, "constructor", &[]);
    let rendered = fixture.render(diagnostic);
    assert!(rendered.contains("cannot infer type"), "{rendered}");
    assert!(
        rendered.contains("add a type annotation at this definition"),
        "{rendered}"
    );
}

#[test]
fn call_failures_carry_the_data_the_renderer_needs() {
    let fixture = Fixture::new("[[call:callee()]];");
    for (callee, payload, message) in [
        (
            Ty::Bool,
            DiagnosticPayload::NotCallable { actual: Type::Bool },
            "cannot call a value of type Bool",
        ),
        (
            Ty::function(vec![Ty::Int], Ty::Bool),
            DiagnosticPayload::Arity {
                expected: 1,
                actual: 0,
            },
            "expected 1 arguments, found 0",
        ),
    ] {
        let mut body = TypeResolver::new();
        body.call(&callee, &[], &fixture.origin("call", OriginKind::Call));
        let result = body.finish();
        assert_eq!(result.diagnostics.as_slice()[0].payload, payload);
        let diagnostic = only_diagnostic(&result);
        fixture.assert_labels(&diagnostic, "call", &[]);
        let rendered = fixture.render(diagnostic);
        assert!(rendered.contains(message), "{rendered}");
    }
}

#[test]
fn infinite_type_payload_keeps_the_rejected_types_after_later_inference() {
    let fixture = Fixture::new("let [[definition:v]] = [[recursive:v]];");
    let mut body = TypeResolver::new();
    let variable = body.fresh(fixture.origin("definition", OriginKind::Definition));
    body.equal(
        &variable,
        &Ty::vector(variable.clone()),
        fixture.origin("recursive", OriginKind::Assignment),
    );
    body.equal(
        &variable,
        &Ty::Int,
        fixture.origin("definition", OriginKind::Annotation),
    );
    let result = body.finish();
    let error = &result.diagnostics.as_slice()[0];
    let DiagnosticPayload::InfiniteType {
        expected: Type::Unknown(hole),
        actual,
    } = &error.payload
    else {
        unreachable!("recursive equality should preserve its unavailable variable");
    };
    assert_eq!(*actual, Type::Vec(Box::new(Type::Unknown(hole.clone()))));
    assert_eq!(hole.causes(), &[error.id]);
    let diagnostic = only_diagnostic(&result);
    fixture.assert_labels(&diagnostic, "recursive", &[]);
    let rendered = fixture.render(diagnostic);
    assert!(rendered.contains("type would contain itself"), "{rendered}");
}

#[test]
fn return_inference_explains_its_declaration_without_receiver_transfer_labels() {
    let fixture = Fixture::new(concat!(
        "fn flags(enabled: Bool) -> [[annotation:Vec<Bool>]] {\n",
        "    let mut values = Vec::new();\n",
        "    if (enabled) { return [[return:values]]; };\n",
        "    [[receiver:values]].[[method:push]]([[bad:4]]);\n",
        "    values\n",
        "}\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["return", "annotation", "method"]);
    let rendered = fixture.render(errors[0].clone());
    assert!(
        rendered.contains("this return infers `values` as `Vec<Bool>`"),
        "{rendered}"
    );
    assert!(rendered.contains("declared return type"), "{rendered}");
    assert!(
        rendered.contains("arguments to this method are incorrect"),
        "{rendered}"
    );
    assert_eq!(rendered.matches("infers").count(), 1, "{rendered}");
}

#[test]
fn a_local_definition_establishes_its_type_once_across_aliases() {
    let fixture = Fixture::new(concat!(
        "let initial = [[definition:4]];\n",
        "let mut alias = initial;\n",
        "alias = [[bad:false]];\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["definition"]);
    let rendered = fixture.render(errors[0].clone());
    assert_eq!(
        rendered.matches("inferred as `Int`").count(),
        1,
        "{rendered}"
    );
}

#[test]
fn incorrect_function_arguments_identify_the_callee() {
    let fixture = Fixture::new(concat!(
        "fn accept(value: Bool) -> () {}\n",
        "[[callee:accept]]([[bad:4]]);\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["callee"]);
    let rendered = fixture.render(errors[0].clone());
    assert!(
        rendered.contains("arguments to this function are incorrect"),
        "{rendered}"
    );
}

#[test]
fn call_context_describes_argument_count_failures_but_not_non_callable_values() {
    let fixture = Fixture::new(concat!(
        "fn accept(value: Bool) -> () {}\n",
        "[[callee:accept]]();\n",
        "true();\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert_eq!(errors[0].labels.len(), 1);
    assert_eq!(
        errors[0].labels[0].span,
        fixture.origin("callee", OriginKind::Call).span
    );
    let rendered = fixture.render(errors[0].clone());
    assert!(
        rendered.contains("arguments to this function are incorrect"),
        "{rendered}"
    );
    assert!(errors[1].labels.is_empty(), "{:?}", errors[1]);
}

#[test]
fn compatible_uses_and_aliases_preserve_the_first_element_requirement() {
    let fixture = Fixture::new(concat!(
        "let mut values = Vec::new();\n",
        "values.push([[first:4]]);\n",
        "values.push(5);\n",
        "let mut alias = values;\n",
        "alias.[[method:push]]([[bad:false]]);\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["first", "method"]);
}

#[test]
fn function_components_keep_their_own_establishments_through_calls() {
    let fixture = Fixture::new(concat!(
        "[[definition:f]] [[shape:shape]] [[parameter:parameter]] ",
        "[[result:result]] [[call:call]] [[bad:bad]]",
    ));
    let mut body = TypeResolver::new();
    let defined = fixture.origin("definition", OriginKind::Definition);
    let callable = body.fresh(defined.clone());
    let parameter = body.fresh(defined.clone());
    let result = body.fresh(defined);
    body.equal(
        &callable,
        &Ty::function(vec![parameter.clone()], result.clone()),
        fixture.origin("shape", OriginKind::Definition),
    );
    body.equal(
        &parameter,
        &Ty::Int,
        fixture.origin("parameter", OriginKind::Annotation),
    );
    body.equal(
        &result,
        &Ty::Bool,
        fixture.origin("result", OriginKind::Annotation),
    );
    let result = body.call(
        &callable,
        &[compose_types::Argument {
            ty: Ty::Int,
            origin: fixture.origin("call", OriginKind::Argument { index: 0 }),
        }],
        &fixture.origin("call", OriginKind::Call),
    );
    body.equal(
        &Ty::Int,
        &result,
        fixture.origin("bad", OriginKind::Assignment),
    );
    fixture.assert_labels(&only_diagnostic(&body.finish()), "bad", &["result"]);
}

#[test]
fn rejected_function_equality_does_not_establish_a_parameter_type() {
    let fixture =
        Fixture::new("[[definition:f]] [[rejected:rejected]] [[accepted:accepted]] [[bad:bad]]");
    let mut body = TypeResolver::new();
    let parameter = body.fresh(fixture.origin("definition", OriginKind::Definition));
    body.equal(
        &Ty::function(vec![parameter.clone()], Ty::Bool),
        &Ty::function(vec![Ty::Int], Ty::Unit),
        fixture.origin("rejected", OriginKind::Argument { index: 0 }),
    );
    body.equal(
        &parameter,
        &Ty::Bool,
        fixture.origin("accepted", OriginKind::Annotation),
    );
    body.equal(
        &parameter,
        &Ty::Int,
        fixture.origin("bad", OriginKind::Assignment),
    );
    let result = body.finish();
    let errors = result.diagnostics.as_slice();
    assert_eq!(errors.len(), 2);
    fixture.assert_labels(&errors[0].to_source_diagnostic(), "rejected", &[]);
    fixture.assert_labels(&errors[1].to_source_diagnostic(), "bad", &["accepted"]);
}

#[test]
fn projecting_a_known_function_result_preserves_its_establishment() {
    let fixture = Fixture::new(concat!(
        "fn flag() -> Bool { true }\n",
        "let f = [[definition:flag]];\n",
        "let mut result = f();\n",
        "result = [[bad:4]];\n",
    ));
    let report = compose_types::check_file(&fixture).expect("source exists");
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["definition"]);
}
