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
        interface Named { fn name(self) -> String; concrete fn make() -> Self; }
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

#[test]
fn applied_conversions_and_mixed_defaults_use_checked_type_arguments() {
    let source = r#"
        interface From<T> { concrete fn from(value: T) -> Self; }
        interface Into<T> { fn into(self) -> T; }
        class Label { number: Int }
        impl From<Int> for Label { concrete fn from(value: Int) -> Self { Label { number: value } } }
        impl<T,U> Into<U> for T where U: concrete From<T> { fn into(self) -> U { U::from(self) } }
        impl<T> From<T> for T { concrete fn from(value:T) -> Self { value } }
        fn convert<T,U>(value:T) -> U where T: concrete Into<U> { value.into() }
        let label: Label = convert(42);
        println(label.number);
        let alias: Label = label.into();
        alias.number = 7;
        println(label.number);
        interface Named {
            concrete fn same(self, other:Self) -> Bool;
            fn ready(self) -> Bool { self.same(self) }
        }
        impl Named for Label { concrete fn same(self,other:Self) -> Bool { true } }
        let named:Named = label;
        println(named.ready());
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("42\n7\ntrue\n");
}

#[test]
fn standard_prelude_conversions_preserve_reference_identity() {
    let source = r#"
        class Label { number:Int }
        impl From<Int> for Label { concrete fn from(value:Int) -> Self { Label {number:value} } }
        fn convert<T,U>(value:T) -> U where T: concrete Into<U> { value.into() }
        let label:Label = convert(42);
        let alias:Label = label.into();
        alias.number = 9;
        println(label.number);
        let number:Int = 7.into();
        println(number);
        let other = Label::from(5);
        println(other.number);
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("9\n7\n5\n");
}

#[test]
fn explicitly_registered_rust_from_supplies_source_into_evidence() {
    let mut world = TestWorld::new();
    world
        .library
        .register_from_cloned::<bool, i64>("compose_library")
        .unwrap();
    let mut vm = Machine::new(&world);
    eval_code_with_vm(
        &mut vm,
        &world,
        "let value:Int = true.into(); println(value);",
    )
    .assert_no_errors()
    .assert_stdout("1\n");
    assert!(compose_types::check_file(&world).unwrap().is_valid());
}

#[test]
fn qualified_conversion_forms_share_the_same_checked_witness() {
    let source = r#"
        class Label { number:Int }
        impl From<Int> for Label { concrete fn from(value:Int) -> Self { Label {number:value} } }
        let a:Label = From<Int>::from(1);
        let b = <Label as From<Int>>::from(2);
        let c = Into<Label>::into(3);
        println(a.number,b.number,c.number);
        let erased:Into<Label> = 4;
        let d = Into<Label>::into(erased);
        println(d.number);
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("1 2 3\n4\n");
}

#[test]
fn concrete_method_local_generics_are_alpha_renamed_for_execution() {
    let source = r#"
        class Label { number:Int }
        impl From<Int> for Label { concrete fn from(value:Int) -> Self { Label {number:value} } }
        interface Maker { concrete fn make<T>(self) -> T where T: concrete From<Int>; }
        impl Maker for Label { concrete fn make<U>(self) -> U where U: concrete From<Int> { U::from(11) } }
        let result:Label = Label {number:0}.make();
        println(result.number);
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source).assert_no_errors().assert_stdout("11\n");
}

#[test]
fn applied_interface_dispatch_preserves_arguments_through_erasure() {
    let source = r#"
        interface Compare<T> { fn eq(self, other:T) -> Bool; }
        class Label {}
        impl Compare<Int> for Label { fn eq(self,other:Int) -> Bool { true } }
        impl Compare<String> for Label { fn eq(self,other:String) -> Bool { false } }
        fn compare<T,U>(a:T,b:U) -> Bool where T: Compare<U> { a.eq(b) }
        let label = Label {};
        println(compare(label,1),compare(label,"text"));
        let numbers:Compare<Int> = label;
        let strings:Compare<String> = label;
        println(numbers.eq(1),strings.eq("text"));
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("true false\ntrue false\n");
}

#[test]
fn equality_uses_directional_applied_contract_and_negates_the_same_method() {
    let source = r#"
        class Label { number:Int }
        impl PartialEq<Int> for Label { fn eq(self,other:Int) -> Bool { self.number == other } }
        fn equal<T,U>(left:T,right:U) -> Bool where T: PartialEq<U> { left == right }
        let label = Label {number:4};
        println(label == 4, label != 4, equal(label,3));
        println(1 == 1, true != false, "a" == "b", () == ());
        let erased:PartialEq<Int> = label;
        println(erased == 4);
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("true false false\ntrue true false true\ntrue\n");
}

#[test]
fn bounded_interface_defaults_retain_the_applied_generic_evidence() {
    let source = r#"
        interface Builder<T> where T: concrete From<Int> { fn make(self) -> T { T::from(12) } }
        class Container<T> { value:T }
        impl<T> Builder<T> for Container<T> where T: concrete From<Int> {}
        fn build<T,U>(container:U) -> T where T: concrete From<Int>, U: Builder<T> { container.make() }
        let container = Container {value:0};
        let number:Int = build(container);
        println(number);
        let erased:Builder<Int> = container;
        println(erased.make());
    "#;
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source)
        .assert_no_errors()
        .assert_stdout("12\n12\n");
}

#[test]
fn identity_conversion_preserves_first_class_functions() {
    let source = "let original:Fn(Int)->Int = {x=>x+1}; let copied:Fn(Int)->Int = original.into(); println(original(4),copied(4));";
    let checked = compose_types::check_file(&TestWorld::from_str(source)).unwrap();
    assert!(checked.is_valid(), "{:?}", checked.source_diagnostics());
    eval_code(source).assert_no_errors().assert_stdout("5 5\n");
}
