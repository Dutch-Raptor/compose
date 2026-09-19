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
