use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_syntax::{FileId, Source};
use compose_types::{EvidenceSource, NormalizedArgument, PlaceCapability, Type, check_file};
use std::io::{Read, Write};

struct TestWorld {
    source: Source,
    library: Library,
    policy: compose_library::diag::DiagnosticPolicy,
    world: compose_test_support::TestWorld,
}

impl TestWorld {
    fn new(text: &str) -> Self {
        let world = compose_test_support::TestWorld::builder()
            .entrypoint("check.cmps", compose_test_support::body(text))
            .build()
            .expect("fixture");
        Self {
            source: world.entrypoint_src(),
            library: world.library.clone(),
            policy: compose_library::diag::DiagnosticPolicy::default(),
            world,
        }
    }

    fn check_file(&self) -> compose_types::FileCheckResult {
        check_file(self).expect("fixture source")
    }
}
impl World for TestWorld {
    fn files(&self) -> &dyn compose_syntax::Vfs {
        &compose_syntax::NoFiles
    }

    /// Tests never run programs, so they observe a fixed clock.
    fn now(&self) -> std::time::Duration {
        std::time::Duration::ZERO
    }

    fn diagnostic_policy(&self) -> compose_library::diag::DiagnosticPolicy {
        self.policy.clone()
    }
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
fn applied_interfaces_and_concrete_evidence_are_checked_symbolically() {
    assert_valid(
        r"
        interface From<T> { concrete fn from(value: T) -> Self; }
        interface Into<T> { fn into(self) -> T; }
        class Label { number: Int }
        impl From<Int> for Label { concrete fn from(value: Int) -> Self { Label { number: value } } }
        impl<T, U> Into<U> for T where U: concrete From<T> { fn into(self) -> U { U::from(self) } }
        let label: Label = 42.into();
        let another = Label::from(1);
    ",
    );
    assert_valid(
        r#"
        interface Compare<T> { fn eq(self, other: T) -> Bool; }
        class Label {}
        impl Compare<Int> for Label { fn eq(self, other: Int) -> Bool { true } }
        impl Compare<String> for Label { fn eq(self, other: String) -> Bool { false } }
        let label = Label {};
        let first: Bool = label.eq(1);
        let second: Bool = label.eq("text");
    "#,
    );
    let report = check(
        r"
        interface Named { fn name(self) -> String; concrete fn same(self, other: Self) -> Bool; }
        fn same<T>(a: T, b: T) -> Bool where T: Named { a.same(b) }
    ",
    );
    assert!(!report.is_valid());
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|d| d.labels.iter().any(|label| label
                .message
                .contains("guarantees only its dynamic members"))),
        "{:?}",
        report.source_diagnostics()
    );
    assert_valid(
        r"
        interface Named { concrete fn same(self, other: Self) -> Bool; }
        fn same<T>(a: T, b: T) -> Bool where T: concrete Named { a.same(b) }
    ",
    );
}

#[test]
fn reserved_forwarding_checks_the_combined_conversion_graph() {
    let base = r"
        interface From<T> { concrete fn from(value: T) -> Self; }
        interface Into<T> { fn into(self) -> T; }
        impl<T, U> Into<U> for T where U: concrete From<T> { fn into(self) -> U { U::from(self) } }
        impl<T> From<T> for T { concrete fn from(value: T) -> Self { value } }
        class Label {}
    ";
    assert_valid(base);
    let illegal = format!(
        "{base} impl From<Into<Label>> for Label {{ concrete fn from(value: Into<Label>) -> Self {{ Label {{}} }} }}"
    );
    let errors = check(&illegal).source_diagnostics();
    assert!(
        errors
            .iter()
            .any(|e| e.message.contains("reserved for dynamic forwarding")),
        "{errors:?}"
    );
    assert_valid(&format!(
        "{base} impl From<Into<Int>> for Label {{ concrete fn from(value: Into<Int>) -> Self {{ Label {{}} }} }}"
    ));
    let report = check(
        "interface Named { fn name(self) -> String; } impl Named for Named { fn name(self) -> String { \"override\" } }",
    );
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|e| e.message.contains("reserved"))
    );
}

#[test]
fn concrete_signatures_defaults_and_overrides_preserve_declared_requirements() {
    assert_valid(
        r"
        interface Named {
            concrete fn same(self, other: Self) -> Bool;
            fn ready(self) -> Bool { self.same(self) }
        }
        class Label {}
        impl Named for Label { concrete fn same(self, other: Self) -> Bool { true } }
    ",
    );
    assert_valid(
        "class Selfish {} interface Named { fn accept(self, value: Vec<Selfish>) -> (); }",
    );
    for source in [
        "interface Named { fn make() -> Self; }",
        "interface Named { fn same(self, other: Vec<Self>) -> Bool; }",
        "interface Named { fn apply<T>(self, value: T) -> T; }",
        "interface Named { fn inspect(self) -> () where Self: Named; }",
        "interface Named { fn name(self) -> String; } fn f<T>(x: Named) -> () where T: concrete Named { x.name(); } fn g(x: Named) -> () { f(x); }",
        "interface Named {} impl<T> Named for Int { }",
    ] {
        assert!(!check(source).is_valid(), "accepted {source}");
    }
    let source = r"
        interface Named {}
        interface Apply { concrete fn apply<T>(self, x:T) -> () where T: Named; }
        class Label {}
        impl Apply for Label { concrete fn apply<T>(self,x:T) -> () where T: concrete Named {} }
    ";
    assert!(
        check(source)
            .source_diagnostics()
            .iter()
            .any(|d| d.message.contains("cannot strengthen"))
    );
}

#[test]
fn omitted_function_and_member_results_default_to_unit() {
    for source in [
        "fn main() {} let result: () = main();",
        "fn stop() { panic(\"stop\"); } let f: fn() -> () = stop;",
        "class Item {} impl Item { fn touch(self) {} fn make() -> Self { Item {} } } let result: () = Item::make().touch();",
        "interface Touch { fn touch(self); } class Item {} impl Touch for Item { fn touch(self) {} } let value: Touch = Item {}; let result: () = value.touch();",
    ] {
        assert_valid(source);
    }
    for source in [
        "fn value() { 4 }",
        "class Item {} impl Item { fn value(self) { 4 } }",
        "fn value() {} let result: Int = value();",
    ] {
        assert!(!check(source).is_valid(), "accepted {source}");
    }
}

#[test]
fn checks_declared_functions_and_module_bindings() {
    let world = TestWorld::new("fn answer() -> Int { 4 } let n = answer();");
    let report = check_file(&world).expect("source exists");
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .expressions()
            .bodies()
            .values()
            .any(|body| body.binding_types().values().any(|ty| *ty == Type::Int))
    );
}

#[test]
fn output_callables_defaults_and_never() {
    for source in [
        "print(); println(1, true, (), \"text\", [1, 2]); assert(true); assert(false, message: \"details\");",
        "fn fail() -> ! { panic(\"failed\"); } fn number() -> Int { fail(); return 4; }",
        "fn emit(...values: Display, suffix: String = \"!\") -> () { println(values, suffix); } emit(1, true, suffix: \"?\"); let f: fn(...Display, suffix?: String) -> () = emit; f(1);",
        "let offset = 2; let add = { value: Int = offset => value }; let result: Int = add();",
        "fn show<T>(value: T) -> () where T: Display { println(value); } show(1); show(\"text\");",
        "let die = { => panic(\"failed\"); return 4; }; let f: fn() -> Int = die;",
    ] {
        assert_valid(source);
    }
    for source in [
        "println({ => 1 });",
        "assert(1);",
        "assert(true, unknown: \"bad\");",
        "fn invalid() -> Int { panic(\"failed\"); return false; }",
        "fn invalid() -> ! { 4 }",
        "fn invalid(value: Int, other: Int = value) -> Int { other }",
        "fn show<T>(value: T) -> () { println(value); }",
    ] {
        let report = if source.contains("other: Int = value") {
            check_recovering(source, compose_test_support::Stage::Resolve, &["E0011"])
        } else {
            check(source)
        };
        assert!(!report.is_valid(), "accepted {source}");
    }
    let report = check("fn f() -> Int { panic(\"x\"); return 4; return 5; }");
    assert_eq!(report.messages().warnings().len(), 1);
}

#[test]
fn source_interface_witnesses_and_coercions() {
    assert_valid(
        "interface Named { fn name(self) -> String; concrete fn make() -> Self; } class Label { text: String } impl Named for Label { fn name(self) -> String { self.text } fn make() -> Self { Label { text: \"created\" } } } let value: Named = Label::make(); let text = value.name();",
    );
    let report = check(
        "class Label { text: String } impl Display for Label { fn display(self) -> String { self.text } } fn show(value: Display) -> String { value.display() } let label = Label { text: \"hello\" }; let text = show(label);",
    );
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .expressions()
            .bodies()
            .values()
            .any(|body| !body.coercions().is_empty())
    );
    assert_valid(
        "interface Named { fn name(self) -> String; } class Label { text: String } impl Named for Label { fn name(self) -> String { self.text } } fn name(value: Named) -> String { value.name() } let text = name(Label { text: \"hello\" });",
    );
    assert_valid(
        "fn text<T>(value: T) -> String where T: Display { value.display() } let n = text(1);",
    );
    assert_valid(
        "interface Named { fn name(self) -> String; } class Wrapper<T> { value: T } impl<T> Named for Wrapper<T> where T: Display { fn name(self) -> String { self.value.display() } } let n: Named = Wrapper { value: 1 };",
    );
    assert_valid(
        "interface A { fn a(self) -> String; } interface B { fn b(self) -> String; } fn both<T>(value: T) -> () where T: A + B, T: Display { println(value.a(), value.b(), value); }",
    );
    for source in [
        "class Label { text: String } impl Display for Label { fn display(self) -> Int { 1 } }",
        "class Label { text: String } impl Display for Label {}",
        "impl Display for Int { fn display(self) -> String { \"x\" } }",
        "class Label { text: String } impl Display for Label { fn display(self) -> String { self.text } } impl Display for Label { fn display(self) -> String { self.text } }",
        "let values = [1,2]; let packed: Vec<Display> = values;",
        "interface Named { fn name(self) -> String; } fn consume<T>(value: T) -> () where T: Named { println(value); }",
    ] {
        assert!(!check(source).is_valid(), "accepted {source}");
    }
    assert_valid("let packed: Vec<Display> = [1, true, \"text\"]; println(packed);");
}

#[test]
fn evidence_retains_bound_slots_and_nested_implementation_requirements() {
    let report = check(
        "interface Named { fn name(self) -> String; } class Wrapper<T> { value: T } impl<T> Named for Wrapper<T> where T: Display { fn name(self) -> String { self.value.display() } } let named: Named = Wrapper { value: 1 };",
    );
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .expressions()
            .bodies()
            .values()
            .flat_map(|body| body.coercions().values())
            .map(compose_types::CheckedCoercion::evidence)
            .any(|evidence| matches!(
                &evidence.source,
                EvidenceSource::Implementation { arguments, .. }
                    if matches!(
                        arguments.as_slice(),
                        [compose_types::CheckedEvidence {
                            source: EvidenceSource::Implementation { .. },
                            ..
                        }]
                    )
            ))
    );

    let report = check(
        "fn text<T>(value: T) -> String where T: Display { value.display() } let result = text(1);",
    );
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .expressions()
            .bodies()
            .values()
            .flat_map(|body| body.evidence().values())
            .flatten()
            .any(|evidence| matches!(
                evidence.source,
                EvidenceSource::Bound { index }
                    if index == compose_typeinfo::EvidenceParameterSlot::from_index(0)
            ))
    );
}

#[test]
fn body_checking_and_member_discovery_use_collected_interface_contracts() {
    let world = TestWorld::new(
        r"
        interface Named { fn name(self) -> String; }
        class Wrapper<T> { value: T }
        impl<T> Named for Wrapper<T> where T: Display {
            fn name(self) -> String { self.value.display() }
        }
        fn integer_name() -> String { Wrapper { value: 1 }.name() }
        fn boolean_name() -> String { Wrapper { value: true }.name() }
        let item = Wrapper { value: 1 };
        let text = item.name();
        ",
    );
    let report = world.check_file();
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    let (span, receiver) = report
        .expressions()
        .bodies()
        .values()
        .flat_map(compose_types::TypingResult::expression_types)
        .find_map(|(expression, ty)| {
            let span = report.source().expression_ids().get_span(*expression)?;
            let range = span.range()?;
            (&world.source.text()[range] == "item").then_some((span, ty))
        })
        .expect("checked receiver");
    let members = report.receiver_members(receiver, &[], span);
    assert!(members.iter().any(|member| member.name == "name"));
}

#[test]
fn callable_modes_and_dead_code_preserve_type_identity() {
    assert_valid(
        "let f: fn(a?: Int, b?: Bool) -> Int = { b: Bool = true, a: Int = 1 => a }; let x = f(b: false);",
    );
    assert_valid("let captured = 2; let f = { value: Int = captured => value }; let x: Int = f();");
    assert_valid("fn f() -> ! { panic(\"x\"); let f = { => 1 }; f() }");
    assert_valid("let die = { => panic(\"x\"); { => true } }; let f: fn() -> Int = die;");
    for (source, stage) in [
        (
            "fn bad(...values: Int = 1) -> () {}",
            compose_test_support::Stage::Parse,
        ),
        (
            "fn bad(...values: Int, more: Int) -> () {}",
            compose_test_support::Stage::Check,
        ),
        (
            "fn bad(value: Int, value: Int) -> () {}",
            compose_test_support::Stage::Check,
        ),
        (
            "assert(true, message: \"x\", false);",
            compose_test_support::Stage::Check,
        ),
        (
            "assert(true, message: \"x\", message: \"y\");",
            compose_test_support::Stage::Check,
        ),
        ("fn f();", compose_test_support::Stage::Check),
    ] {
        let world = compose_test_support::TestWorld::from_body(source);
        let result = compose_types::fixture::check_fixture(
            &world,
            &compose_test_support::AnalysisContract::ordinary(stage),
        )
        .expect("fixture source");
        assert_eq!(
            result.reached(),
            stage,
            "{source}: {:?}",
            result.frontend.stages
        );
        assert!(!result.errors().is_empty(), "accepted {source}");
    }
}

#[test]
fn checks_contextual_lambdas_local_placeholders_and_implicit_captures() {
    let report = check(
        "fn apply(f: fn(Int) -> Int, value: Int) -> Int { f(value) }\n\
         let offset = 1;\n\
         let increment: fn(_) -> _ = { value => value + offset };\n\
         let result = apply(increment, 2);\n\
         let replace: fn(Int) -> Int = { mut value => value = 2; value };\n\
         let length: fn(String) -> Int = ({ value => value.len() });\n\
         let functions: Vec<fn(Int) -> Int> = [{ value => value + 1 }];\n\
         let choose: fn(Int) -> Int = if (true) { { value => value + 1 } } else { { value => value + 2 } };",
    );
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    let captures = report
        .expressions()
        .bodies()
        .values()
        .flat_map(|body| body.captures().values())
        .flatten()
        .collect::<Vec<_>>();
    assert_eq!(captures.len(), 1);
    assert_eq!(captures[0].ty, Type::Int);
    assert_ne!(captures[0].binding, captures[0].source);
}

#[test]
fn later_uses_resolve_lambda_member_obligations() {
    assert_valid(
        "fn apply(f: fn(Vec<Int>) -> (), value: Vec<Int>) -> () { f(value) }\n\
         let append = { values => values.push(1); };\n\
         apply(append, Vec::new());",
    );
}

#[test]
fn captured_bindings_cannot_be_reassigned() {
    let text = "let value = 1; let change = { => value = 2; };";
    let report = check(text);
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].message, "captured bindings cannot be reassigned");
    assert!(
        errors[0]
            .hints
            .iter()
            .any(|hint| hint.contains("local copy"))
    );
}

#[test]
fn deferred_member_cascades_cross_higher_order_calls_and_captures() {
    let text = r#"
        class Document { text: String }
        class Envelope { document: Document }
        impl Envelope {
            fn open(self) -> Document { self.document }
        }
        impl Document {
            fn contents(self) -> String { self.text }
        }
        let measure = { envelope => envelope.open().contents().len() };
        let apply = { operation, input => operation(input) };
        let lengths = Vec::new();
        let append = { value => lengths.push(value) };
        append(apply(measure, Envelope { document: Document { text: "hello" } }));
    "#;
    let report = check(text);
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    let envelope = expression_type(
        &report,
        text,
        r#"Envelope { document: Document { text: "hello" } }"#,
    );
    let measure = Type::function(vec![envelope.clone()], Type::Int);
    assert_eq!(expression_type(&report, text, "measure"), measure);
    assert_eq!(
        expression_type(&report, text, "apply"),
        Type::function(vec![measure, envelope], Type::Int),
    );
    assert_eq!(
        expression_type(&report, text, "append"),
        Type::function(vec![Type::Int], Type::Unit),
    );
    assert_eq!(
        expression_type(&report, text, "envelope.open().contents().len()"),
        Type::Int,
    );
    let captures: Vec<_> = report
        .expressions()
        .bodies()
        .values()
        .flat_map(|body| body.captures().values())
        .flatten()
        .collect();
    assert_eq!(captures.len(), 1);
    assert_eq!(captures[0].ty, vector_type(Type::Int));
}

#[test]
fn deferred_members_follow_receiver_aliases_through_later_lambdas() {
    let text = r#"
        let length = { value => value.len() };
        let relay = { operation, input => operation(input) };
        let forward = { argument => relay(length, argument) };
        let result = forward("hello");
    "#;
    let report = check(text);
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert_eq!(expression_type(&report, text, "value.len()"), Type::Int,);
    assert_eq!(
        expression_type(&report, text, "forward"),
        Type::function(vec![Type::Str], Type::Int),
    );
}

#[test]
fn deferred_member_checks_ignore_rejected_parameter_bindings() {
    // The rejected callable match reaches the parameter before its result conflicts.
    // Its temporary String binding must not resolve the pending len access.
    let text = r#"
        fn reject(operation: fn(String) -> Bool) {}
        let length = { value => value.len(); 1 };
        reject(length);
        let result = length([true]);
    "#;
    let report = check(text);
    let errors = report.source_diagnostics();
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(
        expression_type(&report, text, "length"),
        Type::function(vec![vector_type(Type::Bool)], Type::Int),
    );
    assert_eq!(expression_type(&report, text, "value.len()"), Type::Int);
}

#[test]
fn unresolved_member_chains_request_annotations_without_lookup_errors() {
    let report = check("let inspect = { value => value.open().contents().len() };");
    let errors = report.source_diagnostics();
    // Intermediate call results retain their own annotation origins, in addition
    // to the lambda's parameter and final result.
    assert_eq!(errors.len(), 3, "{errors:?}");
    assert!(
        errors
            .iter()
            .all(|error| error.message.contains("cannot infer")),
        "{errors:?}",
    );
}

#[test]
fn lambdas_are_monomorphic_and_must_resolve_concretely() {
    assert_valid("let identity = { value => value }; let one: Int = identity(1);");

    let reused = check(
        "let identity = { value => value }; let one: Int = identity(1); let flag: Bool = identity(true);",
    );
    assert!(!reused.is_valid(), "accepted a polymorphic local lambda");

    let unresolved = check("let identity = { value => value };");
    assert_eq!(
        unresolved
            .source_diagnostics()
            .iter()
            .filter(|diagnostic| diagnostic.message.contains("cannot infer"))
            .count(),
        1,
        "{:?}",
        unresolved.source_diagnostics()
    );
}

#[test]
fn nested_lambdas_capture_transitively_and_keep_return_boundaries() {
    assert_valid(
        "let offset = 1; let make = { value => { extra => value + extra + offset } }; let add = make(2); let result: Int = add(3);",
    );
    assert_valid(
        "fn outer() -> Bool { let f: fn(Int) -> Int = { value => return value; }; f(1); true }",
    );
}

#[test]
fn inference_placeholders_work_recursively_only_in_local_annotations() {
    assert_valid(
        "let values: Vec<_> = [1, 2]; let mapper: fn(_) -> Vec<_> = { value => [value] }; let result: Vec<Int> = mapper(1);",
    );
    for text in [
        "fn bad(value: _) -> Int { 1 }",
        "fn bad(value: Int) -> _ { value }",
    ] {
        let report = check(text);
        assert!(!report.is_valid(), "accepted `{text}`");
        assert!(report.source_diagnostics().iter().any(|diagnostic| {
            diagnostic
                .message
                .contains("only allowed in local annotations")
        }));
    }
}

#[test]
fn recursive_lambdas_remain_unresolved() {
    let report = check_recovering(
        "let recurse = { value => recurse(value) }; recurse(1);",
        compose_test_support::Stage::Resolve,
        &["E0011"],
    );
    assert!(!report.is_valid());
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|diagnostic| diagnostic.message.contains("unresolved symbol")),
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn declaration_views_join_metadata_and_types_and_reject_unavailable_declarations() {
    use compose_typeinfo::{FieldId, FunctionId};
    use compose_types::{DeclaredType, FieldInfo, FunctionInfo};
    let report = check("class Point { value: Int } fn read(point: Point) -> Int { point.value }");
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    let find_symbol = |name: &str| {
        *report
            .source()
            .resolution()
            .symbol_table()
            .iter()
            .find(|(_, symbol)| symbol.name.as_str() == name)
            .expect("declaration symbol")
            .0
    };
    let function_id = report
        .source()
        .resolution()
        .symbol_table()
        .function_id(find_symbol("read"))
        .expect("callable identity");
    let field_id = report
        .source()
        .resolution()
        .symbol_table()
        .field_id(find_symbol("value"))
        .expect("field identity");
    let function: FunctionInfo<'_> = report.function(function_id).expect("callable declaration");
    let field: FieldInfo<'_> = report.field(field_id).expect("field declaration");
    assert_eq!(function.symbol.id(), function_id);
    assert_eq!(function.symbol.metadata().name.as_str(), "read");
    assert_eq!(function.signature.result, DeclaredType::Int);
    assert_eq!(field.symbol.id(), field_id);
    assert_eq!(field.symbol.metadata().name.as_str(), "value");
    assert_eq!(*field.ty, DeclaredType::Int);
    assert!(
        report
            .function(FunctionId::from_symbol(field_id.symbol()))
            .is_none()
    );
    assert!(
        report
            .field(FieldId::from_symbol(function_id.symbol()))
            .is_none()
    );
    assert!(
        report
            .function(FunctionId::from_symbol(compose_resolve::SymbolId::fresh()))
            .is_none()
    );
    assert!(
        report
            .field(FieldId::from_symbol(compose_resolve::SymbolId::fresh()))
            .is_none()
    );
}

struct CheckedReport {
    report: compose_types::FileCheckResult,
    errors: Vec<compose_library::SourceDiagnostic>,
}
impl std::ops::Deref for CheckedReport {
    type Target = compose_types::FileCheckResult;
    fn deref(&self) -> &Self::Target {
        &self.report
    }
}
impl std::ops::DerefMut for CheckedReport {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.report
    }
}
impl CheckedReport {
    fn source_diagnostics(&self) -> Vec<compose_library::SourceDiagnostic> {
        self.errors.clone()
    }
}
fn check(text: &str) -> CheckedReport {
    check_with_contract(
        text,
        &compose_test_support::AnalysisContract::ordinary(compose_test_support::Stage::Check),
    )
}
fn check_recovering(
    text: &str,
    stage: compose_test_support::Stage,
    codes: &[&str],
) -> CheckedReport {
    check_with_contract(
        text,
        &compose_test_support::AnalysisContract::ordinary(compose_test_support::Stage::Check)
            .recovering(stage, codes.iter().copied()),
    )
}
fn check_with_contract(
    text: &str,
    contract: &compose_test_support::AnalysisContract,
) -> CheckedReport {
    let world = TestWorld::new(text);
    let checked =
        compose_types::fixture::check_fixture(&world.world, contract).expect("source exists");
    assert_eq!(
        checked.reached(),
        compose_test_support::Stage::Check,
        "upstream contract failed for {text}: {:?}",
        checked.frontend.stages
    );
    let report = checked.report.expect("reached checker");
    let errors = report
        .source_diagnostics()
        .into_iter()
        .map(|d| world.world.map_diagnostic(d))
        .collect();
    CheckedReport { report, errors }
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
    let source = TestWorld::new(text).source;
    let prefix = source.text().find(text).expect("authored body");
    let start = prefix + text.rfind(snippet).expect("snippet exists");
    report
        .expressions()
        .bodies()
        .values()
        .flat_map(compose_types::TypingResult::expression_types)
        .find(|(id, _)| {
            report
                .source()
                .expression_ids()
                .get_span(**id)
                .and_then(compose_syntax::Span::range)
                .is_some_and(|range| {
                    range.start == start && source.text()[range].trim_end() == snippet
                })
        })
        .map(|(_, ty)| ty.clone())
        .expect("expression has a type")
}

#[test]
fn checked_bodies_export_normalized_calls_and_place_capabilities() {
    let text = concat!(
        "fn choose(first: Int, ...rest: Int, message: String = \"default\") -> Int { first }\n",
        "fn main() -> Int { let mut value = 1; value = choose(value, 2, 3); value }\n",
    );
    let source = TestWorld::new(text).source;
    let report = check(text);
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());

    let (_, call) = report
        .expressions()
        .bodies()
        .values()
        .flat_map(compose_types::TypingResult::normalized_calls)
        .find(|(id, _)| {
            report
                .source()
                .expression_ids()
                .get_span(**id)
                .and_then(compose_syntax::Span::range)
                .is_some_and(|range| &source.text()[range] == "choose(value, 2, 3)")
        })
        .expect("normalized call");
    assert_eq!(call.arguments.len(), 3);
    assert!(matches!(call.arguments[0], NormalizedArgument::Explicit(_)));
    assert!(matches!(
        &call.arguments[1],
        NormalizedArgument::Variadic(arguments) if arguments.len() == 2
    ));
    assert_eq!(call.arguments[2], NormalizedArgument::Default);

    let mutable_values = report
        .expressions()
        .bodies()
        .values()
        .flat_map(compose_types::TypingResult::place_capabilities)
        .filter(|(id, capability)| {
            **capability == PlaceCapability::Mutable
                && report
                    .source()
                    .expression_ids()
                    .get_span(**id)
                    .and_then(compose_syntax::Span::range)
                    .is_some_and(|range| &source.text()[range] == "value")
        })
        .count();
    assert!(
        mutable_values >= 3,
        "all uses of the mutable local are places"
    );
}

#[test]
fn generic_call_arguments_establish_unit_before_the_local_annotation() {
    let text = concat!(
        "fn identity<T>(value: T) -> T { value }\n",
        "fn map<T, U>(f: fn(T) -> U, input: T) -> U { f(input) }\n",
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
        vector_type(Type::Int)
    );
}

#[test]
fn branch_joining_discard_and_return_precedence_follow_source_order() {
    assert_valid("fn f(b: Bool) -> Int { if (b) { return 1; } else { 2 } }");
    assert_valid("fn f() -> () { if (true) { 4; } }");
    for text in ["let a = if (true) { 4 } else { false };", "if (true) { 4 }"] {
        let report = check(text);
        assert_eq!(
            report.messages().errors().len(),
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
    for text in ["let n: Bool = 4;", "let x = 1; x = 2;", "let n: Int;"] {
        assert!(!check(text).is_valid(), "accepted {text}");
    }
}

#[test]
fn mutable_parameters_only_allow_local_rebinding() {
    assert_valid(
        "fn replace(mut current: Int, replacement: Int) -> Int { current = replacement; current } let original = 1; let result = replace(original, 2);",
    );
    assert_valid("let values: Vec<Int> = Vec::new(); values.push(4);");
}

#[test]
fn parameter_mutability_is_not_part_of_function_type_identity() {
    assert_valid(
        "fn replace(mut value: Int) -> Int { value = 2; value } fn apply(f: fn(Int) -> Int) -> Int { f(1) } let result = apply(replace);",
    );
}

#[test]
fn checks_generic_class_literals_fields_and_identity_preserving_mutation() {
    let report = check(
        "class Box<T> { value: T, label: String } let boxed = Box { label: \"x\", value: 4 }; let value: Int = boxed.value; boxed.value = 5;",
    );
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    let layout = report
        .declarations()
        .class_layouts()
        .iter()
        .find(|layout| layout.ty.to_string().starts_with("Box<"))
        .expect("Box layout");
    assert_eq!(layout.type_parameters.len(), 1);
    assert_eq!(layout.fields[0].name, "value");
    assert_eq!(layout.fields[0].slot.index(), 0);
    assert_eq!(layout.fields[1].name, "label");
    assert_eq!(layout.fields[1].slot.index(), 1);
    assert_eq!(
        report
            .field_layout(layout.fields[1].id)
            .expect("field layout")
            .1
            .slot
            .index(),
        1
    );
    assert_valid("class Node { next: Node }");
}

#[test]
fn associated_type_declarations_and_assignments_resolve_through_the_program() {
    assert_valid(
        "
        class Foo {}
        interface Iterator { type Item; }
        impl Iterator for Foo { type Item = Foo; }
        ",
    );
    let report = check_recovering(
        "
        class Foo {}
        interface Iterator { type Item; }
        impl Iterator for Foo { type Item = Missing; }
        ",
        compose_test_support::Stage::Resolve,
        &["E0011"],
    );
    assert!(!report.is_valid());
}

/// A container interface whose implementations select `Item` differently.
const CONTAINERS: &str = "
    interface Container {
        type Item;
        fn get(self) -> Self::Item;
    }
    class Boxed { value: Int }
    impl Container for Boxed {
        type Item = Int;
        fn get(self) -> Int { self.value }
    }
    class Named { name: String }
    impl Container for Named {
        type Item = String;
        fn get(self) -> Self::Item { self.name }
    }
";

/// Asserts that checking `text` reports a diagnostic with exactly `message`.
fn assert_reports(text: &str, message: &str) {
    let report = check(text);
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|diagnostic| diagnostic.message == message),
        "{text}: expected {message:?}, got {:?}",
        report.source_diagnostics()
    );
}

#[test]
fn projections_normalize_through_the_selected_implementation() {
    let text = format!(
        "{CONTAINERS}
        fn first<C>(container: C) -> C::Item where C: Container {{ container.get() }}
        fn qualified<C: Container>(container: C) -> <C as Container>::Item {{ first(container) }}
        let number: Int = first(Boxed {{ value: 1 }});
        let name: String = qualified(Named {{ name: \"x\" }});
        let direct: <Boxed as Container>::Item = 3;
        let inferred = first(Boxed {{ value: 2 }});
        let local: Vec<<Named as Container>::Item> = [\"y\"];
        "
    );
    assert_valid(&text);
    let report = check(&text);
    assert_eq!(
        expression_type(&report, &text, "first(Boxed { value: 2 })"),
        Type::Int
    );
}

#[test]
fn generic_bodies_keep_projections_symbolic() {
    let declarations = format!(
        "{CONTAINERS}
        interface Pair {{ type Left; type Right; }}
        "
    );
    for invalid in [
        "fn leak<C: Container>(container: C) -> Int { container.get() }",
        "fn swap<P: Pair>(left: P::Left) -> P::Right { left }",
        "fn take(value: <Boxed as Container>::Item) {} take(true);",
    ] {
        let text = format!("{declarations}{invalid}");
        assert!(!check(&text).is_valid(), "accepted {invalid}");
    }
    assert_valid(&format!(
        "{declarations}
        fn same<P: Pair>(left: P::Left) -> <P as Pair>::Left {{ left }}
        "
    ));
}

#[test]
fn projection_results_do_not_select_implementations() {
    assert_reports(
        &format!(
            "{CONTAINERS}
            fn first<C: Container>(container: C) -> C::Item {{ container.get() }}
            let wrong: Bool = first(Boxed {{ value: 1 }});
            "
        ),
        "expected Bool, found Int",
    );
    assert_reports(
        &format!("{CONTAINERS} let missing: <Int as Container>::Item = 1;"),
        "Int does not implement Container",
    );
}

#[test]
fn implementations_must_assign_each_declared_member_once() {
    for (text, message) in [
        (
            "interface I { type Item; type Item; }",
            "associated type `Item` is declared more than once",
        ),
        (
            "interface I { type Item; } class C {} impl I for C { type Item = Int; type Item = Bool; }",
            "associated type `Item` is assigned more than once",
        ),
        (
            "interface I { type Item; } class C {} impl I for C { type Item = Int; type Other = Int; }",
            "`Other` is not an associated type of the implemented interface",
        ),
        (
            "interface I { type Item; } class C {} impl I for C {}",
            "missing associated type `Item` in interface implementation",
        ),
        (
            "interface I { type A; type B; } class C {} impl I for C { type A = Self::B; type B = Self::A; }",
            "associated type `A` is defined in terms of itself",
        ),
        (
            "interface I { type Item; } interface J {} impl<T: I> J for T::Item {}",
            "implementation headers cannot contain associated type projections",
        ),
    ] {
        assert_reports(text, message);
    }
}

#[test]
fn implementation_methods_compare_projections_by_assignment() {
    assert_reports(
        "interface I { type Item; fn get(self) -> Self::Item; }
        class C {}
        impl I for C { type Item = Int; fn get(self) -> Bool { true } }",
        "method does not match its interface signature",
    );
    assert_valid(
        "interface I { type Item; fn get(self) -> Self::Item; }
        class C {}
        impl I for C { type Item = Int; fn get(self) -> Self::Item { 1 } }",
    );
}

#[test]
fn shorthand_projections_require_one_bound_declaring_the_member() {
    for (text, message) in [
        (
            "interface I { type Item; } fn f<T>(value: T) -> T::Item { value }",
            "`T` has no associated type `Item`",
        ),
        (
            "interface L { type Item; } interface R { type Item; } fn f<T: L + R>(value: T) -> T::Item { value }",
            "ambiguous associated type `Item`",
        ),
        (
            "interface I { type Item; } fn f<T>(value: <T as I>::Item) {}",
            "projection target is not bounded by this interface",
        ),
        (
            "interface I { type Item; } fn f<T: I>(value: <T as I>::Missing) {}",
            "unknown associated type `Missing`",
        ),
        // The member segment must not be mistaken for the contextual `Self` type.
        (
            "class C {} impl C { fn f(self) -> C::Self { self } }",
            "`C` has no associated type `Self`",
        ),
        (
            "interface I { type Item; } fn f(x: I<Item = Int>) {}",
            "associated type bindings on interface values are not supported yet",
        ),
    ] {
        assert_reports(text, message);
    }
    assert_valid(
        "interface L { type Item; } interface R { type Item; }
        fn f<T: L + R>(value: <T as L>::Item) -> <T as L>::Item { value }",
    );
}

#[test]
fn bindings_fix_projections_for_bodies_and_callers() {
    let declarations = format!(
        "{CONTAINERS}
        fn number<C: Container<Item = Int>>(container: C) -> Int {{ container.get() }}
        fn echo<C, T>(container: C, value: T) -> C::Item where C: Container<Item = T> {{ value }}
        "
    );
    assert_valid(&format!(
        "{declarations}
        let a: Int = number(Boxed {{ value: 1 }});
        let b: String = echo(Named {{ name: \"x\" }}, \"y\");
        "
    ));
    assert!(
        !check(&format!(
            "{declarations} let wrong: Int = number(Named {{ name: \"x\" }});"
        ))
        .is_valid()
    );
    for (text, message) in [
        (
            "interface I { type Item; } fn f<T: I<Missing = Int>>() {}",
            "unknown associated type `Missing`",
        ),
        (
            "interface I { type Item; } fn f<T: I<Item = Int, Item = Bool>>() {}",
            "associated type `Item` is bound more than once",
        ),
        (
            "interface I { type Item; } class C {} impl<T> C where T: I<Item = Int> {}",
            "associated type bindings are only supported in function and method bounds",
        ),
    ] {
        assert_reports(text, message);
    }
}

#[test]
fn checks_generic_inherent_associated_and_receiver_methods() {
    assert_valid(
        r"
        class Box<T> { value: T }
        impl<T> Box<T> {
            pub fn make(value: T) -> Self { Self { value } }
            pub fn get(self) -> T { self.value }
        }
        let boxed: Box<Int> = Box::make(4);
        let value: Int = boxed.get();
        let unbound: fn(Box<Int>) -> Int = Box::get;
        ",
    );

    for invalid in [
        "impl Vec<Int> { fn first(self) -> Int { 1 } }",
        "class Item {} impl Item { fn make() -> Self { Self {} } fn make() -> Self { Self {} } }",
    ] {
        assert!(!check(invalid).is_valid(), "accepted {invalid}");
    }
}

#[test]
fn checks_extension_and_member_generic_parameters() {
    assert_valid(
        r#"
        interface FromStr {
            concrete fn from_str(value: String) -> Self;
        }
        impl FromStr for Int {
            concrete fn from_str(value: String) -> Self { 4 }
        }
        extension StringParse for String {
            fn parse<T>(self) -> T where T: concrete FromStr { T::from_str(self) }
        }
        let value: Int = "4".parse();

        extension<T> VecFallback for Vec<T> {
            fn fallback(self, value: T) -> T { value }
        }
        let fallback: Int = [1].fallback(2);
        "#,
    );
}

#[test]
fn extension_parameters_may_be_connected_to_the_target_by_predicates() {
    assert_valid(
        r#"
        interface From<T> {}
        impl From<Int> for String {}
        class Foo<T> { value: T }
        extension<T, U> Related for Foo<T> where U: From<T> {
            fn retain(self, value: U) -> U { value }
        }
        let retained: String = Foo { value: 1 }.retain("value");

        extension<T, U, V> TransitivelyRelated for Foo<T>
        where U: From<T>, V: From<U> {
        }
        "#,
    );
}

#[test]
#[expect(
    clippy::panic,
    reason = "a missing diagnostic fails the test with every diagnostic shown"
)]
fn extension_parameters_must_constrain_the_target() {
    for (source, parameter) in [
        (
            r#"
        extension<T> Unused for String {
            fn value(self) -> Int { 1 }
        }
        "#,
            "T",
        ),
        (
            r#"
        interface Marker {}
        extension<T> BoundOnly for String where T: Marker {
            fn value(self) -> Int { 1 }
        }
        "#,
            "T",
        ),
        (
            r#"
        extension<T> MethodOnly for String {
            fn convert(self, value: T) -> T { value }
        }
        "#,
            "T",
        ),
        (
            r#"
        interface From<T> {}
        class Foo<T> {}
        extension<T, U, V> Disconnected for Foo<T> where U: From<V> {}
        "#,
            "U",
        ),
    ] {
        let report = check(source);
        assert!(!report.is_valid(), "accepted {source}");
        let diagnostics = report.source_diagnostics();
        let Some(diagnostic) = diagnostics.iter().find(|diagnostic| {
            diagnostic.message == format!("type parameter `{parameter}` is unconstrained")
        }) else {
            panic!("{diagnostics:?}");
        };
        assert_eq!(
            diagnostic.label_message.as_deref(),
            Some("not connected to the extension target")
        );
        assert!(diagnostic.labels.iter().any(|label| label.message
            == format!("no predicate connects `{parameter}` to this target type")));
        assert!(diagnostic.notes.iter().any(
            |note| note
                == "an extension parameter must appear in the target type or share a predicate with a parameter connected to it"
        ));
        assert_eq!(diagnostic.hints.len(), 2);
    }
}

#[test]
#[expect(
    clippy::panic,
    reason = "a missing diagnostic fails the test with every diagnostic shown"
)]
fn implementation_parameters_must_connect_to_the_header() {
    assert_valid(
        r#"
        interface From<T> {}
        interface Marker {}
        impl From<Int> for String {}
        class Foo<T> { value: T }

        impl<T, U> Foo<T> where U: From<T> {
            fn retain(self, value: U) -> U { value }
        }
        let retained: String = Foo { value: 1 }.retain("value");

        impl<T, U> Marker for Foo<T> where U: From<T> {}
        "#,
    );

    for (source, parameter) in [
        (
            r#"
            class Foo<T> {}
            impl<T> Foo<Int> {}
            "#,
            "T",
        ),
        (
            r#"
            interface Marker {}
            class Foo<T> {}
            impl<T> Marker for Foo<Int> {}
            "#,
            "T",
        ),
        (
            r#"
            interface From<T> {}
            interface Marker {}
            class Foo<T> {}
            impl<T, U, V> Marker for Foo<T> where U: From<V> {}
            "#,
            "U",
        ),
    ] {
        let report = check(source);
        assert!(!report.is_valid(), "accepted {source}");
        let diagnostics = report.source_diagnostics();
        let Some(diagnostic) = diagnostics.iter().find(|diagnostic| {
            diagnostic.message == format!("type parameter `{parameter}` is unconstrained")
        }) else {
            panic!("{diagnostics:?}");
        };
        assert_eq!(
            diagnostic.label_message.as_deref(),
            Some("not connected to the implementation header")
        );
        assert_eq!(diagnostic.hints.len(), 2);
    }
}

#[test]
fn extension_lookup_respects_scope_ambiguity_and_inherent_priority() {
    let scoped = check(
        r#"
        {
            extension LocalIdentity for String {
                fn identity<T>(self, value: T) -> T { value }
            }
            let inside: Int = "inside".identity(1);
        }
        let outside: Int = "outside".identity(1);
        "#,
    );
    assert!(!scoped.is_valid());

    let ambiguous = check(
        r#"
        extension First for String { fn value(self) -> Int { 1 } }
        extension Second for String { fn value(self) -> Int { 2 } }
        let value: Int = "x".value();
        "#,
    );
    assert!(!ambiguous.is_valid());

    assert_valid(
        r#"
        class Text {}
        impl Text { fn value(self) -> Int { 1 } }
        extension OtherValue for Text { fn value(self) -> Bool { true } }
        let value: Int = Text {}.value();
        "#,
    );
}

#[test]
fn generic_extension_bounds_are_checked_at_use_sites() {
    let report = check(
        r#"
        interface Named { fn name(self) -> String; }
        extension<T> VecNames for Vec<T> where T: Named {
            fn name_of(self, value: T) -> String { value.name() }
        }
        let value: String = [true].name_of(true);
        "#,
    );

    assert!(!report.is_valid());
}

#[test]
fn signatures_are_independent_and_generic_references_instantiate_freshly() {
    assert_valid("let a = id(4); let b = id(true); fn id<T>(x: T) -> T { x }");
    assert_valid("fn recur(x: Int) -> Int { recur(x) }");
    assert_valid("fn outer(x: Int) -> Int { fn inner<T>(v: T) -> T { v } inner(x) }");
    assert_valid(
        "fn apply(f: fn(Int) -> Int) -> Int { f(4) } fn id(x: Int) -> Int { x } let n = apply(id);",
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
    let report = check_recovering(text, compose_test_support::Stage::Resolve, &["E0011"]);
    assert_eq!(
        report.messages().errors().len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    assert_eq!(
        expression_type(&report, text, "make(4)"),
        vector_type(Type::Int)
    );
    let text = "fn make() -> Vec<Missing> { Vec::new() } let a = make();";
    let report = check_recovering(text, compose_test_support::Stage::Resolve, &["E0011"]);
    assert_eq!(
        report.messages().errors().len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    let ty = expression_type(&report, text, "make()");
    let unknown = match &ty {
        Type::App(_, element) => match &element[0] {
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
            .all(|cause| report.messages().errors().contains_key(cause))
    );
    for text in [
        "fn missing(x) -> Int { 4 } let a = missing(true);",
        "fn missing() { 4 } let a = missing();",
        "let missing: Vec<Absent> = Vec::new();",
    ] {
        let report = if text.contains("Absent") {
            check_recovering(text, compose_test_support::Stage::Resolve, &["E0011"])
        } else if text.starts_with("fn missing(x)") {
            check_recovering(text, compose_test_support::Stage::Parse, &["<uncoded>"])
        } else {
            check(text)
        };
        assert_eq!(
            report.messages().errors().len(),
            1,
            "{text}: {:?}",
            report.source_diagnostics()
        );
    }
}

#[test]
fn malformed_bodies_do_not_block_readable_signatures_or_other_functions() {
    let text = "fn broken() -> Int { let x = ; 1 } fn wrong() -> Bool { 4 } let n = broken();";
    let report = check_recovering(text, compose_test_support::Stage::Parse, &["E0008"]);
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
        "fn f(x: fn(Int) ->) -> Int { 1 }",
        "fn f<T<Int>>() -> Int { 4 }",
        "fn f() -> () { let x = ; }",
    ] {
        let _ = check_file(&TestWorld::new(text)).expect("recovery source exists");
    }
}

#[test]
fn a_public_block_local_item_is_reported_once_and_still_checked() {
    let text = "pub fn helper() -> Int { 1 } let x = helper(); let y: Bool = x;";
    let report = check(text);
    let messages: Vec<_> = report
        .source_diagnostics()
        .iter()
        .map(|diagnostic| diagnostic.message.to_string())
        .collect();
    assert_eq!(
        messages,
        [
            "block-local items cannot be public",
            "expected Bool, found Int"
        ]
    );
    assert!(!report.is_valid());
    assert_eq!(expression_type(&report, text, "helper()"), Type::Int);
}

#[test]
fn a_public_let_is_reported_once_and_keeps_its_value() {
    let text = "pub let x = 1; let y: Bool = x;";
    let report = check(text);
    let messages: Vec<_> = report
        .source_diagnostics()
        .iter()
        .map(|diagnostic| diagnostic.message.to_string())
        .collect();
    assert_eq!(
        messages,
        [
            "`let` bindings cannot be public",
            "expected Bool, found Int"
        ]
    );
}

#[test]
fn a_named_argument_written_with_equals_is_checked_as_named() {
    let text = "fn f(a: Int, b: Int = 0) -> Int { a + b } let r = f(1, b = true); let s: Bool = r;";
    let report = check(text);
    let messages: Vec<_> = report
        .source_diagnostics()
        .iter()
        .map(|diagnostic| diagnostic.message.to_string())
        .collect();
    assert_eq!(
        messages,
        [
            "expected Int, found Bool",
            "named arguments use `:`, not `=`",
            "expected Bool, found Int"
        ]
    );
}

#[test]
fn unknown_values_block_cascades_without_hiding_independent_errors() {
    let text = "let x = missing; let y = x; y(1); fn bad() -> Bool { 4 }";
    let report = check_recovering(text, compose_test_support::Stage::Resolve, &["E0011"]);
    assert_eq!(
        report.messages().errors().len(),
        2,
        "{:?}",
        report.source_diagnostics()
    );
    let text = "fn known(x: Int) -> Bool { true } let out = known(false);";
    let report = check(text);
    assert_eq!(report.messages().errors().len(), 1);
    assert_eq!(expression_type(&report, text, "known(false)"), Type::Bool);
    let report = check("let v = Vec::new();");
    assert_eq!(report.messages().errors().len(), 1);
    assert!(
        report.source_diagnostics()[0]
            .message
            .contains("cannot infer")
    );
}

#[test]
fn module_returns_and_unsupported_constructs_are_diagnosed() {
    for text in ["return 4;", "let a = [1]; a.get(0);", "for (x in 0..2) {}"] {
        assert!(!check(text).is_valid(), "accepted {text}");
    }
}

#[test]
fn completion_propagates_through_conditions_and_call_operands() {
    assert_valid("fn f() -> Int { if ({ return 4; }) { false } else { true } }");
    assert_valid("fn f() -> Int { let x = { return 4; }; x }");
    let text =
        "fn take(a: Int, b: Int) -> Bool { true } fn f() -> Int { take({ return 4; }, missing) }";
    let report = check_recovering(text, compose_test_support::Stage::Resolve, &["E0011"]);
    assert_eq!(
        report.messages().errors().len(),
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
    let report = check_recovering(
        "missing.push(4);",
        compose_test_support::Stage::Resolve,
        &["E0011"],
    );
    assert_eq!(
        report.messages().errors().len(),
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
        report.messages().errors().len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn nested_signature_errors_do_not_discard_the_enclosing_body() {
    let text = "let n = { fn f(x) -> Int { 4 } f(true) };";
    let report = check_recovering(text, compose_test_support::Stage::Parse, &["<uncoded>"]);
    assert_eq!(
        report.messages().errors().len(),
        1,
        "{:?}",
        report.source_diagnostics()
    );
    assert_eq!(expression_type(&report, text, "f(true)"), Type::Int);
}

fn vector_type<V, E>(
    element: compose_typeinfo::TypeExpr<V, E>,
) -> compose_typeinfo::TypeExpr<V, E> {
    compose_typeinfo::TypeExpr::app(<compose_library::foundations::types::VecValue as compose_library::foundations::types::NativeType>::identity(), vec![element])
}

#[test]
fn strings_and_nominal_vectors_use_registered_members() {
    let text = r#"
        fn echo(s: String) -> String { s }
        fn make() -> Vec<String> { Vec::new() }
        let mut words = make();
        words.push(echo("hello"));
        let count: Int = words.len();
        let empty: Bool = words.is_empty();
        let length: Int = echo("hello").len();
        let blank: Bool = "".is_empty();
        let nested: Vec<Vec<Int>> = [[], [1, 2]];
        let result: Vec<Int> = [];
    "#;
    assert_valid(text);
    assert_eq!(
        expression_type(&check(text), text, "make()"),
        vector_type(Type::Str)
    );
    assert_valid("let x = [1]; x.push(2);");
    for bad in [
        r#"let x = [1, "x"];"#,
        r#"let mut x = [1]; x.push("x");"#,
        r#"fn f() -> Int { "x" }"#,
        "let x = [];",
        r#"let x = "a" + "b";"#,
        "[1].get(0);",
        "[1].iter();",
    ] {
        assert!(!check(bad).is_valid(), "accepted {bad}");
    }
}

#[test]
fn unit_loops_check_bodies_and_control_destinations() {
    assert_valid(
        r#"
        fn f(flag: Bool, xs: Vec<Int>) -> () {
            while (flag) { for (x in xs) { if (flag) { continue; } else { break; } }; break; }
        }
        fn find(xs: Vec<Int>) -> Int { for (x in xs) { return x; }; 0 }
        fn generic<T>(xs: Vec<T>) -> () { for (x in xs) { let same: T = x; } }
        let a: () = while (false) { 123 };
        let b: () = for (x in [1, 2]) { "discarded" };
    "#,
    );
    for bad in [
        "while (1) {}",
        "while (true) { break 1; }",
        "break;",
        "continue;",
        "let x: Int = while (false) {};",
        "for (x in [1]) { let y: Bool = x; }",
        "while (false) { let y: Bool = 1; }",
        "for (x in [1]) { x = 2; }",
        "while (true) { fn inner() -> () { break; } break; }",
        "for (x in [1]) {} x;",
        "for (x in [1]) { break true; }",
    ] {
        assert!(
            !(if bad == "for (x in [1]) {} x;" {
                check_recovering(bad, compose_test_support::Stage::Resolve, &["E0011"])
            } else {
                check(bad)
            })
            .is_valid(),
            "accepted {bad}"
        );
    }
}

#[test]
fn supplied_library_controls_nominal_declarations_and_signatures() {
    use compose_typeinfo::semantic::DeclaredType as D;
    use compose_typeinfo::{CallableSignature, DefinitionKind, TypeDefinition, TypeName};
    let first = TypeName::new("Thing");
    let second = TypeName::new("Thing");
    let mut world = TestWorld::new("fn f(x: First) -> Second { x }");
    world.library = Library::empty();
    for (name, id) in [("First", first.clone()), ("Second", second)] {
        world
            .library
            .type_info
            .register_type(
                name,
                TypeDefinition {
                    identity: id.clone(),
                    parameters: vec![],
                    kind: DefinitionKind::Struct(vec![]),
                    methods: vec![],
                },
                D::App(id, vec![]),
            )
            .expect("custom type declaration");
    }
    assert!(!check_file(&world).expect("check").is_valid());
    world.source = Source::new(
        world.source.id(),
        "fn f(x: First) -> First { supplied(x) }".into(),
    );
    world
        .library
        .type_info
        .register_function(
            "supplied",
            CallableSignature {
                bounds: vec![],
                bindings: vec![],
                type_parameters: vec![],
                parameters: vec![compose_typeinfo::FunctionParameter::new(
                    Some("value".into()),
                    D::App(first.clone(), vec![]),
                )],
                result: D::App(first, vec![]),
            },
        )
        .expect("custom function declaration");
    assert!(check_file(&world).expect("check").is_valid());
    world.source = Source::new(world.source.id(), "Vec::new();".into());
    assert!(!check_file(&world).expect("check").is_valid());
    world.source = Source::new(world.source.id(), "[1,2];".into());
    assert!(!check_file(&world).expect("check").is_valid());
    world.source = Source::new(world.source.id(), "fn f(x: String) -> Bool { true }".into());
    assert!(check_file(&world).expect("check").is_valid());
}

#[test]
fn returning_collection_operands_do_not_invent_missing_element_types() {
    assert_valid("fn f() -> Int { [{ return 1; }] }");
    assert_valid("fn f() -> Int { for (x in { return 1; }) { let y: Bool = x; } }");
}

#[test]
fn equality_requires_directional_core_partial_eq_evidence() {
    assert_valid(
        "class Label {} impl PartialEq<Int> for Label { fn eq(self,other:Int) -> Bool { true } } let x = Label{} == 1;",
    );
    for source in [
        "class Label {} let x = Label{} == Label{};",
        "class Label {} impl PartialEq<Int> for Label { fn eq(self,other:Int) -> Bool { true } } let x = 1 == Label{};",
        "let x = 1 == true;",
        "interface PartialEq<T> { fn eq(self,other:T) -> Bool; } class Label {} impl PartialEq<Int> for Label { fn eq(self,other:Int) -> Bool { true } } let x = Label{} == 1;",
    ] {
        assert!(!TestWorld::new(source).check_file().is_valid(), "{source}");
    }
}

#[test]
fn interface_parameter_bounds_are_required_without_calling_members() {
    assert_valid(
        "interface Builder<T> where T: concrete From<Int> { fn make(self) -> T { T::from(1) } } class Label{} impl Builder<Int> for Label {} let builder:Builder<Int> = Label{};",
    );
    assert_valid(
        "interface Builder<T> where T: concrete From<Int> {} fn accept<T>(x:Builder<T>) where T: concrete From<Int> {}",
    );
    for source in [
        "interface Builder<T> where T: concrete From<Int> {} class Label{} impl Builder<String> for Label {}",
        "interface Builder<T> where T: concrete From<Int> {} fn accept(x:Builder<String>) {}",
        "interface Builder<T> where T: concrete From<Int> {} class Container { builder:Builder<String> }",
        "interface Builder<T> where T: concrete From<Int> {} fn accept<T>(x:Builder<T>) {}",
    ] {
        let report = TestWorld::new(source).check_file();
        assert!(!report.is_valid(), "{source}");
    }
}

#[test]
fn empty_existential_advisory_is_suppressible_and_concrete_bounds_are_quiet() {
    let source = "interface Factory { concrete fn make() -> Self; } fn accept(x:Factory) {}";
    let mut world = TestWorld::new(source);
    let report = world.check_file();
    assert!(report.is_valid(), "{:?}", report.source_diagnostics());
    assert!(
        report
            .messages()
            .warnings()
            .iter()
            .any(|warning| warning.code.is_some_and(|code| code.code == "W0002"))
    );
    world.policy.suppressed_warnings.push("W0002".into());
    assert_eq!(*world.check_file().messages().warnings(), Vec::new());
    let report = check(
        "interface Named { fn name(self) -> String; } fn accept<T>(x:T) where T: concrete Named {}",
    );
    assert_eq!(*report.messages().warnings(), Vec::new());
}

#[test]
fn language_core_survives_a_replacement_standard_library() {
    let mut world = TestWorld::new(
        "let equal = 1 == 1; interface HasName { fn name(self) -> String; } fn accept<T>(x:T) where T: Display {}",
    );
    world.library = Library::empty();
    assert!(world.check_file().is_valid());
    world.source = TestWorld::new("let equal = 1.into();").source;
    assert!(!world.check_file().is_valid());
}

#[test]
fn conditional_implementation_cycles_are_not_finite_proofs() {
    let source = "interface A { concrete fn value() -> Int; } interface B {} class Label{} impl A for Label where Label: concrete B { concrete fn value() -> Int { 1 } } impl B for Label where Label: concrete A {} let value = <Label as A>::value();";
    let report = check(source);
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|diagnostic| diagnostic.message.contains("cycl")),
        "{:?}",
        report.source_diagnostics()
    );
    let source = "interface A<T> { concrete fn value() -> Int; } impl<T> A<T> for Int where Int: concrete A<Vec<T>> { concrete fn value() -> Int { 1 } } let value = <Int as A<Int>>::value();";
    let report = check(source);
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|diagnostic| diagnostic.message.contains("exhaust")),
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn concrete_evidence_belongs_to_one_applied_bound() {
    assert_valid(
        "interface View<T> { concrete fn copy(self) -> Self; fn accept(self,value:T); } fn copy<U>(value:U) -> U where U: View<Int> + concrete View<String> { value.copy() }",
    );
    let report = check(
        "interface View<T> { concrete fn copy(self) -> Self; fn accept(self,value:T); } fn copy<U>(value:U) -> U where U: View<Int> + concrete View<String> { <U as View<Int>>::copy(value) }",
    );
    assert!(!report.is_valid());
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|diagnostic| diagnostic
                .labels
                .iter()
                .any(|label| label.message.contains("only its dynamic members"))),
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn missing_concrete_marker_has_a_precise_self_location_and_working_fix() {
    let source = "interface Compare { fn same(self,other:Self) -> Bool; }";
    let report = check(source);
    let diagnostic = report
        .source_diagnostics()
        .into_iter()
        .find(|diagnostic| diagnostic.message.contains("concrete fn"))
        .expect("missing concrete diagnostic");
    assert_eq!(
        &source[diagnostic.span.range().expect("diagnostic source range")],
        "Self"
    );
    let mut repaired = source.to_owned();
    for patch in &diagnostic.fixes[0].patches {
        patch.apply(&mut repaired);
    }
    assert_valid(&repaired);
}

#[test]
fn concrete_bound_fix_strengthens_only_the_matching_applied_interface() {
    for source in [
        "fn convert<T,U>(value:T)->U where U: From<T> { U::from(value) }",
        "fn convert<T,U>(value:T)->U where U: Display + From<T> + concrete From<String> { <U as From<T>>::from(value) }",
        "interface From<T> { concrete fn from(value:T)->Self; } interface Factory<T> { concrete fn make(value:T)->Self; } impl<T,U> From<T> for Vec<U> where U: Factory<T> { concrete fn from(value:T)->Self { [U::make(value)] } }",
    ] {
        let report = check(source);
        let diagnostics = report.source_diagnostics();
        let diagnostic = diagnostics
            .iter()
            .find(|d| d.code == Some(&compose_error_codes::E0401_CONCRETE_BOUND_REQUIRED))
            .expect("ordinary bound error");
        assert_eq!(diagnostic.fixes.len(), 1, "{diagnostics:?}");
        assert!(
            diagnostic
                .notes
                .iter()
                .any(|note| note.contains("Add `concrete` to also access concrete members"))
        );
        assert!(
            compose_error_codes::lookup("E0401")
                .expect("registered error code")
                .description
                .contains("static dispatch")
        );
        assert_eq!(diagnostic.fixes[0].patches.len(), 1);
        let mut repaired = source.to_owned();
        diagnostic.fixes[0].patches[0].apply(&mut repaired);
        assert_eq!(
            repaired.matches("concrete ").count(),
            source.matches("concrete ").count() + 1
        );
        assert_valid(&repaired);
    }
}

#[test]
fn absent_or_erased_concrete_evidence_does_not_offer_a_bound_fix() {
    for source in [
        "interface Factory { concrete fn make()->Self; } fn make<T>()->T { <T as Factory>::make() }",
        "interface Factory { fn view(self); concrete fn copy(self)->Self; } fn copy(value:Factory) { value.copy(); }",
    ] {
        let report = check(source);
        assert!(!report.is_valid());
        assert!(
            report
                .source_diagnostics()
                .iter()
                .all(|d| d.fixes.is_empty())
        );
    }
}

#[test]
fn concrete_bound_error_explanation_examples_match_the_static_checker() {
    // Static documentation contracts check generic bodies without execution.
    let explanation = compose_error_codes::lookup("E0401")
        .expect("registered error code")
        .description;
    let mut examples = 0;
    for block in explanation.split("```") {
        if let Some(source) = block
            .strip_prefix("compose stage(check) error(E0401)\n")
            .or_else(|| block.strip_prefix("compose stage(check) error(E0401)\r\n"))
        {
            let diagnostics = check(source).source_diagnostics();
            assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
            assert_eq!(diagnostics[0].code, compose_error_codes::lookup("E0401"));
            examples += 1;
        } else if let Some(source) = block
            .strip_prefix("compose stage(check)\n")
            .or_else(|| block.strip_prefix("compose stage(check)\r\n"))
        {
            assert_valid(source);
            examples += 1;
        }
    }
    assert_eq!(examples, 3);
}

#[test]
fn generic_implementation_slots_match_nested_function_types() {
    assert_valid(
        "interface Call<T> { fn run(self,input:T) -> Int; } class Label{} impl<T> Call<fn(T)->T> for Label { fn run(self,input:fn(T)->T)->Int {1} } let result = Label{}.run({x=>x+1});",
    );
}

#[test]
fn an_extension_without_a_target_reports_only_its_syntax_errors() {
    for text in [
        "extension H for { fn half(self) -> Int { 1 } }",
        "extension H for",
    ] {
        let world = TestWorld::new(text);
        let diagnostics = world.check_file().source_diagnostics();
        assert!(!diagnostics.is_empty(), "{text}");
        assert_eq!(
            diagnostics.len(),
            world.source.root_node().errors().len(),
            "{text}: {diagnostics:?}"
        );
    }
}

#[test]
fn a_duplicate_method_in_an_interface_implementation_is_reported() {
    let text = "interface S { fn a(self) -> Int; }
class R {}
impl S for R { fn a(self) -> Int { 1 } fn a(self) -> Int { 2 } }";
    let report = check(text);
    let messages: Vec<_> = report
        .source_diagnostics()
        .iter()
        .map(|diagnostic| diagnostic.message.to_string())
        .collect();
    assert_eq!(messages, ["duplicate implementation member"]);
}
