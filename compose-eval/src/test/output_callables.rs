use super::*;

#[test]
fn milestone_example_runs_as_documented() {
    let source = include_str!("../../../examples/output_callables.cmps");
    let world = TestWorld::from_str(source);
    let snapshot = world.entrypoint_src();
    let graph = compose_project::ModuleGraph {
        modules: vec![compose_project::ModuleNode {
            parent: None,
            name: "root".into(),
            public: true,
            body: snapshot.root_node().span(),
            source: snapshot,
            revision: 0,
            directory: Default::default(),
            children: vec![],
        }],
        diagnostics: vec![],
        lookup_paths: Default::default(),
        source_revision: 0,
    };
    let Warned { value, warnings } = crate::eval_program(&graph, &mut Machine::new(&world));
    TestResult {
        value,
        warnings,
        world,
    }
    .assert_no_errors()
    .assert_stdout("42 items true\n[1, two] done\nhello\n");
}

#[test]
fn output_spacing_and_raw_strings() {
    let result = eval_code(
        "print(); print(\"\", \"\", \"x\"); println(); println(1, true, (), [\"a\", \"b\"]);",
    );
    result
        .assert_no_errors()
        .assert_stdout("  x\n1 true () [a, b]\n");
}

#[test]
fn named_functions_variadics_and_per_call_defaults() {
    let result = eval_code(
        r#"
        fn default_value() -> String { print("default"); "!" }
        fn emit(...values: Display, suffix: String = default_value()) -> () { println(values, suffix); }
        let f = emit;
        f(1, true);
        f("text", suffix: "?");
        f();
    "#,
    );
    result
        .assert_no_errors()
        .assert_stdout("default[1, true] !\n[text] ?\ndefault[] !\n");
}

#[test]
fn default_captures_are_snapshots_and_run_only_when_omitted() {
    let result = eval_code(
        r#"
        let mut value = 3;
        let f = { argument: Int = { print("default"); value } => argument };
        value = 9;
        println(f(argument: { print("explicit"); 4 }));
        println(f());
        println(f());
    "#,
    );
    result
        .assert_no_errors()
        .assert_stdout("explicit4\ndefault3\ndefault3\n");
}

#[test]
fn interface_values_dispatch_to_source_witnesses() {
    let result = eval_code(
        r#"
        class Label { text: String }
        impl Display for Label { fn display(self) -> String { self.text } }
        interface Named { fn name(self) -> String; }
        impl Named for Label { fn name(self) -> String { self.text } }
        fn show(value: Display) -> () { println(value.display()); }
        fn name(value: Named) -> String { value.name() }
        let label = Label { text: "hello" };
        show(label);
        println(label, name(label));
        let packed: Display = label;
        println(packed);
        println(label.display());
        fn generic<T>(value: T) -> String where T: Named { value.name() }
        println(generic(label));
        fn make() -> Display { Label { text: "returned" } }
        println(make().display());
        let maker: Fn() -> Named = { => Label { text: "closure" } };
        println(maker().name());
    "#,
    );
    result
        .assert_no_errors()
        .assert_stdout("hello\nhello hello\nhello\nhello\nhello\nreturned\nclosure\n");
}

#[test]
fn panic_aborts_and_assert_message_is_eager() {
    let result = eval_code("print(\"before\"); panic(\"stop\"); print(\"after\");");
    assert_eq!(result.errors()[0].message, "Panic: stop");
    result.assert_stdout("before");
    let result = eval_code("assert(true, message: { print(\"eager\"); \"message\" });");
    result.assert_no_errors().assert_stdout("eager");
}

#[test]
fn source_callable_results_respect_value_discard() {
    assert_eval(
        "fn no_value() -> () { 4; } assert::eq(no_value(), ()); let discard = { => 4; }; assert::eq(discard(), ()); fn branch() -> () { if (true) { 4; } else { 5; } } assert::eq(branch(), ());",
    );
    assert_eval(
        "fn even(n: Int) -> Bool { if (n == 0) { true } else { odd(n - 1) } } fn odd(n: Int) -> Bool { if (n == 0) { false } else { even(n - 1) } } assert(even(10));",
    );
}

#[test]
fn generic_implementations_and_bound_selected_dispatch() {
    let result = eval_code(
        r#"
        interface Named { fn name(self) -> String; }
        interface Other { fn name(self) -> String; }
        class Wrapper<T> { value: T }
        impl<T> Named for Wrapper<T> where T: Display {
            fn name(self) -> String { self.value.display() }
        }
        impl Other for Wrapper<Int> { fn name(self) -> String { "other" } }
        fn named<T>(value: T) -> String where T: Named { value.name() }
        println(named(Wrapper { value: 42 }));
        let value: Named = Wrapper { value: "text" };
        println(value.name());
    "#,
    );
    result.assert_no_errors().assert_stdout("42\ntext\n");
}

#[test]
fn associated_self_results_do_not_prevent_interface_values() {
    let source = r#"
        interface Named { fn name(self) -> String; fn make() -> Self; }
        class Label { text: String }
        impl Named for Label {
            fn name(self) -> String { self.text }
            fn make() -> Self { Label { text: "created" } }
        }
        let value: Named = Label::make();
        println(value.name());
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("created\n");
}
