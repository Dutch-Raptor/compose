use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_syntax::{FileId, Source};
use compose_types::{Type, check_file};
use std::io::{Read, Write};

struct TestWorld {
    source: Source,
    library: Library,
}

impl TestWorld {
    fn new(text: &str) -> Self {
        Self {
            source: Source::new(FileId::fake("check.cmps"), text.to_owned()),
            library: Library::default(),
        }
    }
}
impl World for TestWorld {
    fn entry_point(&self) -> FileId {
        self.source.id()
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        if id == self.source.id() {
            Ok(self.source.clone())
        } else {
            Err(FileError::NotFound(id.path().0.clone()))
        }
    }
    fn library(&self) -> &Library {
        &self.library
    }
    fn write(
        &self,
        _: &mut dyn FnMut(&mut dyn Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Ok(())
    }
    fn read(&self, _: &mut dyn FnMut(&mut dyn Read) -> std::io::Result<()>) -> std::io::Result<()> {
        Ok(())
    }
}

#[test]
fn checks_declared_functions_and_module_bindings() {
    let world = TestWorld::new("fn answer() -> Int { 4 } let n = answer();");
    let report = check_file(&world).expect("source exists");
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .bodies
            .values()
            .any(|body| body.binding_types.values().any(|ty| *ty == Type::Int))
    );
}

fn check(text: &str) -> compose_types::FileCheckResult {
    check_file(&TestWorld::new(text)).expect("source exists")
}
fn assert_valid(text: &str) {
    let source = TestWorld::new(text).source;
    assert!(
        source.root_node().errors().is_empty(),
        "{:#?}",
        source.root_node()
    );
    let report = check(text);
    assert!(
        report.is_valid(),
        "{text}: {:?}",
        report.source_diagnostics()
    );
}
fn expression_type(report: &compose_types::FileCheckResult, text: &str, snippet: &str) -> Type {
    let start = text.rfind(snippet).expect("snippet exists");
    report
        .bodies
        .values()
        .flat_map(|body| &body.expression_types)
        .find(|(id, _)| {
            report
                .expression_ids
                .get_span(**id)
                .and_then(compose_syntax::Span::range)
                .is_some_and(|range| range.start == start && text[range].trim_end() == snippet)
        })
        .map(|(_, ty)| ty.clone())
        .expect("expression has a type")
}

#[test]
fn generic_call_arguments_establish_unit_before_the_local_annotation() {
    let text = concat!(
        "fn identity<T>(value: T) -> T { value }\n",
        "fn map<T, U>(f: Fn(T) -> U, input: T) -> U { f(input) }\n",
        "fn generic_can_be_unit() -> () { let b: Int = map(identity, ()); }\n",
    );
    let report = check(text);
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].message, "expected Int, found ()");
    assert_eq!(
        &text[errors[0].span.range().expect("source range")],
        "map(identity, ())"
    );
    assert_eq!(expression_type(&report, text, "()"), Type::Unit);
    assert_eq!(
        expression_type(&report, text, "map(identity, ())"),
        Type::Unit
    );
}
#[test]
fn infers_vectors_from_returns_and_pushes_with_precise_conflicts() {
    assert_valid("fn empty() -> Vec<Int> { Vec::new() }");
    let text = "let mut v = Vec::new(); v.push(4); v.push(true);";
    let report = check(text);
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].message, "expected Int, found Bool");
    let span = errors[0].span.range().expect("source range");
    assert_eq!(&text[span], "true");
    assert_eq!(
        expression_type(&report, text, "Vec::new()"),
        Type::Vec(Box::new(Type::Int))
    );
}

#[test]
fn branch_joining_discard_and_return_precedence_follow_source_order() {
    assert_valid("fn f(b: Bool) -> Int { if (b) { return 1; } else { 2 } }");
    assert_valid("fn f() -> () { if (true) { 4; } }");
    for text in ["let a = if (true) { 4 } else { false };", "if (true) { 4 }"] {
        let report = check(text);
        assert_eq!(
            report.diagnostics.len(),
            1,
            "{:?}",
            report.source_diagnostics()
        );
    }
    let text =
        "fn f(b: Bool) -> Vec<Bool> { let mut v = Vec::new(); if (b) { return v; }; v.push(4); v }";
    let errors = check(text).source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(
        &text[errors[0].span.range().expect("range")],
        "4",
        "{errors:?}"
    );
    let text = "fn f() -> Vec<Bool> { let mut v = Vec::new(); v.push(4); v }";
    let errors = check(text).source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(&text[errors[0].span.range().expect("range")], "v");
}

#[test]
fn annotations_assignment_and_small_operator_surface() {
    assert_valid(
        "fn inc(x: Int) -> Int { x + 1 } let mut x: Int = 2; x = inc(x); x += 3; let b: Bool = !false && true || false;",
    );
    let text = "let mut n: Int = 4; n = true;";
    let errors = check(text).source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(&text[errors[0].span.range().expect("range")], "true");
    for text in [
        "let n: Bool = 4;",
        "let x = 1; x = 2;",
        "let v: Vec<Int> = Vec::new(); v.push(4);",
        "let n: Int;",
        "1 == 2",
    ] {
        assert!(!check(text).is_valid(), "accepted {text}");
    }
}

#[test]
fn signatures_are_independent_and_generic_references_instantiate_freshly() {
    assert_valid("let a = id(4); let b = id(true); fn id<T>(x: T) -> T { x }");
    assert_valid("fn recur(x: Int) -> Int { recur(x) }");
    assert_valid("fn outer(x: Int) -> Int { fn inner<T>(v: T) -> T { v } inner(x) }");
    assert_valid(
        "fn apply(f: Fn(Int) -> Int) -> Int { f(4) } fn id(x: Int) -> Int { x } let n = apply(id);",
    );
    for text in [
        "fn wrong<T>(x: T) -> Int { x }",
        "fn outer(x: Int) -> Int { fn inner() -> Int { x } inner() }",
        "fn outer<T>(x: T) -> T { fn inner(y: T) -> T { y } x }",
    ] {
        assert!(!check(text).is_valid(), "accepted {text}");
    }
}

#[test]
fn partial_signatures_preserve_shape_and_report_one_original_error() {
    let text =
        "fn make(x: Missing) -> Vec<Int> { Vec::new() } let a = make(4); let b = make(true);";
    let report = check(text);
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    assert_eq!(
        expression_type(&report, text, "make(4)"),
        Type::Vec(Box::new(Type::Int))
    );
    let text = "fn make() -> Vec<Missing> { Vec::new() } let a = make();";
    let report = check(text);
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    let ty = expression_type(&report, text, "make()");
    let unknown = match &ty {
        Type::Vec(element) => match element.as_ref() {
            Type::Unknown(unknown) => Some(unknown),
            _ => None,
        },
        _ => None,
    }
    .expect("missing annotation preserves Vec<Unknown>");
    assert!(
        unknown
            .causes()
            .iter()
            .all(|cause| report.diagnostics.contains_key(cause))
    );
    for text in [
        "fn missing(x) -> Int { 4 } let a = missing(true);",
        "fn missing() { 4 } let a = missing();",
        "let missing: Vec<Absent> = Vec::new();",
    ] {
        let report = check(text);
        assert_eq!(
            report.diagnostics.len(),
            1,
            "{text}: {:?}",
            report.source_diagnostics()
        );
    }
}

#[test]
fn malformed_bodies_do_not_block_readable_signatures_or_other_functions() {
    let text = "fn broken() -> Int { let x = ; } fn wrong() -> Bool { 4 } let n = broken();";
    let report = check(text);
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 2, "{errors:?}");
    assert!(
        errors
            .iter()
            .any(|error| error.message == "expected Bool, found Int")
    );
    assert_eq!(expression_type(&report, text, "broken()"), Type::Int);
    for text in [
        "fn () -> Int { 1 }",
        "fn f() -> Int",
        "fn f(x: ()) -> () { x }",
        "fn f(x: Fn(Int) ->) -> Int { 1 }",
        "fn f<T<Int>>() -> Int { 4 }",
        "fn f() -> () { let x = ; }",
    ] {
        let _ = check(text);
    }
}

#[test]
fn unknown_values_block_cascades_without_hiding_independent_errors() {
    let text = "let x = missing; let y = x; y(1); fn bad() -> Bool { 4 }";
    let report = check(text);
    assert_eq!(
        report.diagnostics.len(),
        2,
        "{:?}",
        report.source_diagnostics()
    );
    let text = "fn known(x: Int) -> Bool { true } let out = known(false);";
    let report = check(text);
    assert_eq!(report.diagnostics.len(), 1);
    assert_eq!(expression_type(&report, text, "known(false)"), Type::Bool);
    let report = check("let v = Vec::new();");
    assert_eq!(report.diagnostics.len(), 1);
    assert!(
        report.source_diagnostics()[0]
            .message
            .contains("cannot infer")
    );
}

#[test]
fn module_returns_and_unsupported_constructs_are_diagnosed() {
    for text in [
        "return 4;",
        "let text = \"hello\";",
        "let a = [1, 2];",
        "while (true) { 4; }",
    ] {
        let report = check(text);
        assert!(!report.is_valid(), "accepted {text}");
    }
}

#[test]
fn completion_propagates_through_conditions_and_call_operands() {
    assert_valid("fn f() -> Int { if ({ return 4; }) { false } else { true } }");
    assert_valid("fn f() -> Int { let x = { return 4; }; x }");
    let text =
        "fn take(a: Int, b: Int) -> Bool { true } fn f() -> Int { take({ return 4; }, missing) }";
    let report = check(text);
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    assert!(
        report.source_diagnostics()[0]
            .message
            .contains("unresolved symbol")
    );
}

#[test]
fn unresolved_receivers_do_not_produce_mutability_cascades() {
    let report = check("missing.push(4);");
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn diverging_else_if_condition_leaves_no_fallthrough_value() {
    assert_valid(
        "fn f() -> Int { if (true) { return 4; } else if ({ return 5; }) { false } else { true } }",
    );
}
#[test]
fn function_items_are_not_assignment_places() {
    let report = check("fn f() -> Int { 4 } f = f;");
    assert!(!report.is_valid());
}

#[test]
fn unsupported_binding_forms_keep_their_originating_error() {
    let report = check("let [a, b] = 4; let x = a; let y = b;");
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn nested_signature_errors_do_not_discard_the_enclosing_body() {
    let text = "let n = { fn f(x) -> Int { 4 } f(true) };";
    let report = check(text);
    assert_eq!(
        report.diagnostics.len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    assert_eq!(expression_type(&report, text, "f(true)"), Type::Int);
}
