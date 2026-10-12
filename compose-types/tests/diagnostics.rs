mod support;

use compose_types::{DiagnosticPayload, OriginKind, Ty, Type, TypeResolver};
use support::{Fixture, only_diagnostic};

#[test]
fn single_file_checking_does_not_silently_ignore_unlinked_module_items() {
    // Direct single-file API boundary test: linked modules require check_program.
    for text in ["mod child;", "use root::child;", "mod inline { fn f() {} }"] {
        let world = compose_test_support::TestWorld::builder()
            .entrypoint("main.cmps", compose_test_support::module(text))
            .build()
            .expect("single-file fixture");
        let report = compose_types::check_file(&world).expect("single-file check");
        assert!(!report.is_valid());
        assert!(
            report
                .source_diagnostics()
                .iter()
                .any(|d| d.message.contains("require program linking"))
        );
    }
}

#[test]
fn missing_type_has_a_fix_at_the_original_local_binding() {
    let fixture = Fixture::new(concat!(
        "let [[binding:factory]] = [[constructor:Vec::new]];\n",
        "let alias = factory;\n",
    ));
    let report = fixture.check();
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].fixes.len(), 1, "{:?}", errors[0]);
    let fix = &errors[0].fixes[0];
    assert_eq!(fix.message, "give `factory` an explicit type");
    let compose_syntax::Patch::Insert { at, text } = &fix.patches[0] else {
        unreachable!("annotation should be inserted without rewriting the initializer");
    };
    assert_eq!(
        *at,
        fixture
            .origin("binding", OriginKind::Definition)
            .span
            .range()
            .expect("range")
            .end
    );
    assert_eq!(text, ": Fn() -> Vec<Item>");
    let rendered = fixture.render(errors[0].clone());
    assert!(
        rendered.contains("let factory: Fn() -> Vec<Item> = Vec::new"),
        "{rendered}"
    );
    let snippet = fix.snippet.as_ref().expect("interactive annotation edit");
    assert_eq!(snippet.patch.index(), 0);
    assert_eq!(
        snippet.snippet.to_lsp_snippet(),
        concat!(": Fn() -> Vec<$", "{1:Item}>$0")
    );
    assert_eq!(
        &snippet.snippet.text()[snippet.snippet.placeholders()[0].range.clone()],
        "Item"
    );
    let mut engine = compose_syntax::PatchEngine::new();
    engine.add_patches(fix.patches.iter().cloned());
    assert_eq!(
        engine
            .apply_all("let factory = Vec::new;\nlet alias = factory;\n")
            .expect("apply"),
        "let factory: Fn() -> Vec<Item> = Vec::new;\nlet alias = factory;\n"
    );
    assert!(
        !rendered.contains("function return / vector element"),
        "{rendered}"
    );
}

#[test]
fn annotation_fix_uses_the_binding_type_and_links_equal_holes() {
    for (source, replacement, stops) in [
        (
            "fn wrap<T>(value: T) -> Vec<T> { let mut v = Vec::new(); v.push(value); v } let nested = wrap(Vec::new());",
            ": Vec<Vec<Item>>",
            vec![1],
        ),
        (
            "fn identity<T>(value: T) -> T { value } let operation = identity;",
            ": Fn(T) -> T",
            vec![1, 1],
        ),
        (
            "let identity = { value => value };",
            ": Fn(T1) -> T1",
            vec![1, 1],
        ),
        (
            "fn first<T, U>(a: T, b: U) -> T { a } let operation = first;",
            ": Fn(T, U) -> T",
            vec![1, 2, 1],
        ),
        (
            "fn identity<Element>(value: Element) -> Element { value } let operation = identity;",
            ": Fn(Element) -> Element",
            vec![1, 1],
        ),
        (
            "fn identity<Element>(value: Element) -> Element { value } fn keep<Value>(value: Value) -> Value { value } let operation = identity; let alias = keep(operation);",
            ": Fn(Element) -> Element",
            vec![1, 1],
        ),
    ] {
        let fixture = Fixture::new(source);
        let report = fixture.check();
        let errors = report.source_diagnostics();
        assert_eq!(errors.len(), 1, "{errors:?}");
        let fix = &errors[0].fixes[0];
        let snippet = &fix.snippet.as_ref().expect("snippet").snippet;
        assert_eq!(snippet.text(), replacement);
        let actual_stops = snippet
            .placeholders()
            .iter()
            .map(|placeholder| placeholder.tab_stop.to_string())
            .collect::<Vec<_>>();
        let expected_stops = stops
            .into_iter()
            .map(|stop| stop.to_string())
            .collect::<Vec<_>>();
        assert_eq!(actual_stops, expected_stops);
        let mut engine = compose_syntax::PatchEngine::new();
        let mut patches = fix.patches.to_vec();
        let mut filled_annotation = snippet.text().to_string();
        for placeholder in snippet.placeholders().iter().rev() {
            filled_annotation.replace_range(placeholder.range.clone(), "Int");
        }
        let compose_syntax::Patch::Insert { text, .. } = &mut patches[0] else {
            unreachable!("expected insertion");
        };
        *text = filled_annotation.into();
        engine.add_patches(patches);
        let filled = engine.apply_all(source).expect("apply");
        let corrected = Fixture::new(&filled).check();
        assert!(
            corrected.is_valid(),
            "{filled}: {:?}",
            corrected.source_diagnostics()
        );
    }
}

#[test]
fn already_annotated_bindings_and_missing_function_annotations_get_no_insert_fix() {
    for source in [
        "let factory: Vec<Int> = Vec::new;",
        "fn broken(value) { value }",
        "Vec::new();",
    ] {
        let fixture = Fixture::new(source);
        let report = if source.starts_with("fn broken(value)") {
            fixture.check_with_contract(
                &compose_test_support::AnalysisContract::ordinary(
                    compose_test_support::Stage::Check,
                )
                .recovering(compose_test_support::Stage::Parse, ["<uncoded>"]),
            )
        } else {
            fixture.check()
        };
        assert!(!report.is_valid());
        assert!(
            report
                .source_diagnostics()
                .iter()
                .all(|error| error.fixes.is_empty())
        );
    }
}

#[test]
fn inference_requests_identify_the_missing_type_inside_the_definition() {
    for (source, shape, paths) in [
        (
            "let factory = Vec::new;",
            "Fn() -> Vec<?T1>",
            vec!["function return / vector element"],
        ),
        (
            "let empty = Vec::new(); let alias = empty;",
            "Vec<?T1>",
            vec!["vector element"],
        ),
        (
            "fn identity<T>(value: T) -> T { value } let operation = identity;",
            "Fn(?T1) -> ?T1",
            vec!["function parameter 1", "function return"],
        ),
        (
            "let identity = { value => value };",
            "Fn(?T1) -> ?T1",
            vec!["function parameter 1", "function return"],
        ),
        (
            "fn first<T, U>(a: T, b: U) -> T { a } let operation = first;",
            "Fn(?T1, ?T2) -> ?T1",
            vec![
                "function parameter 1",
                "function parameter 2",
                "function return",
            ],
        ),
    ] {
        let fixture = Fixture::new(source);
        let report = fixture.check();
        let errors = report.source_diagnostics();
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert_eq!(
            errors[0].label_message.as_deref(),
            Some(format!("partially inferred type: `{shape}`").as_str())
        );
        assert!(errors[0].notes.is_empty(), "{:?}", errors[0]);
        let rendered = fixture.render(errors[0].clone());
        assert!(
            rendered.contains(&format!("partially inferred type: `{shape}`")),
            "{rendered}"
        );
        for path in paths {
            assert!(!rendered.contains(path), "{rendered}");
        }
        assert!(rendered.contains("an explicit type"), "{rendered}");
        assert!(
            !rendered.contains("type requirement originates here"),
            "{rendered}"
        );
    }
}

#[test]
fn annotation_shapes_only_mark_holes_owned_by_that_request() {
    let fixture = Fixture::new("[[first:first]] [[second:second]] [[broken:broken]]");
    let mut body = TypeResolver::new();
    let first_origin = fixture.origin("first", OriginKind::Definition);
    let second_origin = fixture.origin("second", OriginKind::Definition);
    let first = body.fresh(first_origin.clone());
    let second = body.fresh(second_origin.clone());
    let broken = body.call(&Ty::Bool, &[], &fixture.origin("broken", OriginKind::Call));
    body.record_expression(
        first_origin.expression,
        Ty::function(vec![first, second.clone()], broken),
    );
    body.record_expression(second_origin.expression, second);
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 3);
    let first = result.diagnostics().as_slice()[1].to_source_diagnostic();
    assert_eq!(
        first.label_message.as_deref(),
        Some("partially inferred type: `Fn(?T1, Unknown) -> Unknown`")
    );
    assert_eq!(first.hints[0], "add a type annotation at this definition");
    assert!(first.notes.is_empty());
    let second = result.diagnostics().as_slice()[2].to_source_diagnostic();
    assert_eq!(
        second.label_message.as_deref(),
        Some("partially inferred type: `?T1`")
    );
    assert!(second.notes.is_empty());
}

#[test]
fn generic_names_render_in_messages_type_context_and_declaration_labels() {
    let fixture = Fixture::new(concat!(
        "fn broken_generic<T>(value: T) -> T {\n",
        "    let integer: Int = value;\n",
        "    5\n",
        "}\n",
        "fn nested<Element>(values: Vec<Element>) -> () {\n",
        "    let wrong: Vec<Int> = values;\n",
        "}\n",
        "fn function<A, B>(f: Fn(A) -> B) -> () { let wrong: Fn(Int) -> Int = f; }\n",
    ));
    let report = fixture.check();
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 4, "{errors:?}");
    assert_eq!(errors[0].message, "expected Int, found T");
    assert_eq!(errors[1].message, "expected T, found Int");
    assert_eq!(errors[2].message, "expected Int, found Element");
    assert_eq!(errors[3].message, "expected Int, found A");
    let rendered: String = errors.into_iter().map(|d| fixture.render(d)).collect();
    assert!(rendered.contains("type declared as `T` here"), "{rendered}");
    assert!(
        rendered.contains("type declared as `Vec<Element>` here"),
        "{rendered}"
    );
    assert!(rendered.contains("found type `Vec<Element>`"), "{rendered}");
    assert!(rendered.contains("found type `Fn(A) -> B`"), "{rendered}");
    assert!(!rendered.contains("SymbolId("), "{rendered}");
}

#[test]
fn nested_mismatches_show_full_types_as_well_as_the_conflicting_component() {
    for (source, expected, actual, path) in [
        (
            "fn increment(value: Int) -> Int { value + 1 }\nlet wrong: Fn(Bool) -> Int = increment;",
            "Fn(Bool) -> Int",
            "Fn(Int) -> Int",
            "function parameter 1",
        ),
        (
            "fn make() -> Vec<Int> { Vec::new() }\nlet wrong: Fn() -> Vec<Bool> = make;",
            "Fn() -> Vec<Bool>",
            "Fn() -> Vec<Int>",
            "function return / vector element",
        ),
        (
            "let rows: Vec<Vec<Int>> = Vec::new();\nlet wrong: Vec<Vec<Bool>> = rows;",
            "Vec<Vec<Bool>>",
            "Vec<Vec<Int>>",
            "vector element / vector element",
        ),
    ] {
        let fixture = Fixture::new(source);
        let report = fixture.check();
        let errors = report.source_diagnostics();
        assert_eq!(errors.len(), 1, "{errors:?}");
        let error = &errors[0];
        assert_eq!(error.message, "expected Bool, found Int");
        assert_eq!(error.notes.len(), 1, "{error:?}");
        assert_eq!(
            error.notes[0],
            format!("expected type `{expected}`\n         found type `{actual}`")
        );
        assert!(!fixture.render(error.clone()).contains(path));
        let rendered = fixture.render(error.clone());
        assert!(
            rendered.contains(&format!("expected type `{expected}`")),
            "{rendered}"
        );
        assert!(
            rendered.contains(&format!("found type `{actual}`")),
            "{rendered}"
        );
    }
}

#[test]
fn outer_type_mismatches_do_not_repeat_the_headline_in_notes() {
    for source in ["let wrong: Bool = 1;", "let wrong: Vec<Int> = true;"] {
        let fixture = Fixture::new(source);
        let report = fixture.check();
        let errors = report.source_diagnostics();
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].notes.is_empty(), "{:?}", errors[0]);
    }
}

#[test]
fn full_mismatch_types_are_frozen_before_rollback_and_later_inference() {
    let fixture = Fixture::new("[[definition:value]] [[bad:bad]] [[later:later]]");
    let mut body = TypeResolver::new();
    let parameter = body.fresh(fixture.origin("definition", OriginKind::Definition));
    body.equal(
        &Ty::function(vec![Ty::Int], Ty::Bool),
        &Ty::function(vec![parameter.clone()], Ty::Int),
        fixture.origin("bad", OriginKind::Annotation),
    );
    body.equal(
        &parameter,
        &Ty::Bool,
        fixture.origin("later", OriginKind::Annotation),
    );
    let result = body.finish();
    assert_eq!(result.diagnostics().len(), 1);
    assert_eq!(
        result.diagnostics().as_slice()[0].payload,
        DiagnosticPayload::Mismatch {
            expected: Type::Fn(
                vec![compose_typeinfo::FunctionParameter::positional(Type::Int)],
                Box::new(Type::Bool),
            ),
            actual: Type::Fn(
                vec![compose_typeinfo::FunctionParameter::positional(Type::Int)],
                Box::new(Type::Int),
            ),
        }
    );
    let rendered = fixture.render(only_diagnostic(&result));
    assert!(
        rendered.contains("found type `Fn(Int) -> Int`"),
        "{rendered}"
    );
}

#[test]
fn method_element_requirements_point_to_the_annotation_not_the_receiver_use() {
    let fixture = Fixture::new(concat!(
        "let mut rows: [[annotation:Vec<Vec<Int>>]] = Vec::new();\n",
        "let flags: Vec<Bool> = Vec::new();\n",
        "rows.[[method:push]]([[bad:flags]]);\n",
    ));
    let report = fixture.check();
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["annotation", "method"]);
    let rendered = fixture.render(errors[0].clone());
    assert!(
        rendered.contains("type declared as `Vec<Vec<Int>>` here"),
        "{rendered}"
    );
    assert!(
        !rendered.contains("type inferred as `Int` here"),
        "{rendered}"
    );
}

#[test]
fn declaration_evidence_survives_aliases_and_function_result_projection() {
    for source in [
        concat!(
            "let mut rows: [[annotation:Vec<Vec<Int>>]] = Vec::new();\n",
            "let intermediate = rows;\n",
            "let mut alias = intermediate;\n",
            "let flags: Vec<Bool> = Vec::new();\n",
            "alias.[[method:push]]([[bad:flags]]);\n",
        ),
        concat!(
            "fn make() -> Vec<Vec<Int>> { Vec::new() }\n",
            "let factory: [[annotation:Fn() -> Vec<Vec<Int>>]] = make;\n",
            "let mut rows = factory();\n",
            "let flags: Vec<Bool> = Vec::new();\n",
            "rows.[[method:push]]([[bad:flags]]);\n",
        ),
        concat!(
            "fn append(mut rows: [[annotation:Vec<Vec<Int>>]]) -> () {\n",
            "    let flags: Vec<Bool> = Vec::new();\n",
            "    rows.[[method:push]]([[bad:flags]]);\n",
            "}\n",
        ),
    ] {
        let fixture = Fixture::new(source);
        let report = fixture.check();
        let errors = report.source_diagnostics();
        assert_eq!(errors.len(), 1, "{errors:?}");
        fixture.assert_labels(&errors[0], "bad", &["annotation", "method"]);
        assert!(
            fixture
                .render(errors[0].clone())
                .contains("type declared as")
        );
    }
}

#[test]
fn a_rejected_initializer_does_not_erase_the_locals_declared_type_evidence() {
    let fixture = Fixture::new(concat!(
        "let mut value: [[annotation:Int]] = [[initializer:false]];\n",
        "value = [[assignment:true]];\n",
    ));
    let report = fixture.check();
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 2, "{errors:?}");
    fixture.assert_labels(&errors[0], "initializer", &["annotation"]);
    fixture.assert_labels(&errors[1], "assignment", &["annotation"]);
    assert!(
        fixture
            .render(errors[1].clone())
            .contains("type declared as `Int` here")
    );
}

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
        fixture.origin(
            "integer",
            OriginKind::argument(compose_types::CallArgumentSlot::from_index(0)),
        ),
    );
    body.equal(
        &element,
        &Ty::Bool,
        fixture.origin(
            "boolean",
            OriginKind::argument(compose_types::CallArgumentSlot::from_index(0)),
        ),
    );

    let result = body.finish();
    assert_eq!(
        result.diagnostics().as_slice()[0].payload,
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
        assert_eq!(result.diagnostics().as_slice()[0].payload, payload);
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
        &vector_type(variable.clone()),
        fixture.origin("recursive", OriginKind::Assignment),
    );
    body.equal(
        &variable,
        &Ty::Int,
        fixture.origin("definition", OriginKind::Annotation),
    );
    let result = body.finish();
    let error = &result.diagnostics().as_slice()[0];
    let DiagnosticPayload::InfiniteType {
        expected: Type::Unknown(hole),
        actual,
    } = &error.payload
    else {
        unreachable!("recursive equality should preserve its unavailable variable");
    };
    assert_eq!(*actual, vector_type(Type::Unknown(hole.clone())));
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
    let report = fixture.check();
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
    let report = fixture.check();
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
    let report = fixture.check();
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
    let report = fixture.check();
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
    let report = fixture.check();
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
            name: None,
            ty: Ty::Int,
            origin: fixture.origin(
                "call",
                OriginKind::argument(compose_types::CallArgumentSlot::from_index(0)),
            ),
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
        fixture.origin(
            "rejected",
            OriginKind::argument(compose_types::CallArgumentSlot::from_index(0)),
        ),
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
    let errors = result.diagnostics().as_slice();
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
    let report = fixture.check();
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    fixture.assert_labels(&errors[0], "bad", &["definition"]);
}

fn vector_type<V, E>(
    element: compose_typeinfo::TypeExpr<V, E>,
) -> compose_typeinfo::TypeExpr<V, E> {
    compose_typeinfo::TypeExpr::app(<compose_library::foundations::types::VecValue as compose_library::foundations::types::NativeType>::identity(), vec![element])
}
