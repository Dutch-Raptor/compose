use super::*;
use compose_library::World;

#[test]
fn body_results_and_discard_follow_normal_function_rules() {
    assert_eq!(
        assert_eval_value("let answer = 42; answer", "Int"),
        Value::Int(42)
    );
    assert_eq!(assert_eval("42;"), Value::unit());
    assert_eq!(assert_eval_value("return 7;", "Int"), Value::Int(7));
    let mismatch = eval_value("42;", "Int");
    assert_eq!(mismatch.reached, Stage::Check);
    assert!(!mismatch.errors().is_empty());
    let default = eval_code("42");
    assert_eq!(default.reached, Stage::Check);
    assert!(
        default.errors()[0]
            .notes
            .iter()
            .any(|n| n.contains("generated context"))
    );
}

#[test]
fn static_failures_never_execute_prior_effects_and_fixtures_are_independent() {
    for text in [
        "println(\"bad\"); missing;",
        "println(\"bad\"); let n = 1; n = 2;",
    ] {
        let result = eval_code(text);
        assert!(result.reached < Stage::Run);
        assert!(result.world.stdout().is_empty());
    }
    assert_eval("let private = 1;");
    assert_eq!(eval_code("private;").reached, Stage::Resolve);
}

#[test]
fn module_files_use_normal_linking_and_overlay_edits_reanalyse_dependents() {
    let mut world = TestWorld::builder()
        .entrypoint(
            "main.comp",
            module("mod helper; use helper::value as answer; fn main() { println(answer()); }"),
        )
        .file("helper.cmps", "pub fn value() -> Int { 42 }")
        .build()
        .unwrap();
    eval_fixture(world.clone())
        .assert_no_errors()
        .assert_stdout("42\n");
    world
        .edit("helper.cmps", "pub fn value() -> Bool { true }")
        .unwrap();
    eval_fixture(world.clone())
        .assert_no_errors()
        .assert_stdout("42\ntrue\n");
    world
        .edit(
            "main.comp",
            "mod helper; fn main() { let expected: Int = helper::value(); }",
        )
        .unwrap();
    let result = analyse_fixture(world, AnalysisContract::ordinary(Stage::Check));
    assert_eq!(result.reached, Stage::Check);
    assert!(result.errors().iter().any(|d| !d.labels.is_empty()));
}

#[test]
fn recovery_preserves_symbols_and_types_but_requires_exact_upstream_errors() {
    let world = TestWorld::builder()
        .entrypoint(
            "main.comp",
            body("missing; let [[value:n]] = [[literal:42]]; n;"),
        )
        .markers()
        .build()
        .unwrap();
    let ordinary =
        compose_types::fixture::check_fixture(&world, &AnalysisContract::ordinary(Stage::Check))
            .unwrap();
    assert_eq!(ordinary.reached(), Stage::Resolve);
    assert!(ordinary.report.is_none());
    let contract = AnalysisContract::ordinary(Stage::Check).recovering(Stage::Resolve, ["E0011"]);
    let recovery = compose_types::fixture::check_fixture(&world, &contract).unwrap();
    assert_eq!(recovery.reached(), Stage::Check);
    assert_eq!(recovery.frontend.stages[1].1.len(), 1);
    let checked = recovery.report.unwrap();
    let span = world
        .generated_span(world.marker("main.comp", "literal"))
        .unwrap();
    let id = checked.source.expression_ids.get_expr_id(span).unwrap();
    assert!(
        checked
            .expressions
            .bodies
            .values()
            .any(|body| body.expression_types.get(&id) == Some(&compose_types::Type::Int))
    );
    assert!(
        recovery
            .frontend
            .report
            .unwrap()
            .symbol_table
            .iter()
            .any(|(_, symbol)| symbol.name == "n")
    );
    let mismatch = analyse_fixture(
        world,
        AnalysisContract::ordinary(Stage::Check).recovering(Stage::Resolve, ["E0011", "E0011"]),
    );
    assert_eq!(mismatch.reached, Stage::Resolve);
    assert!(mismatch.world.stdout().is_empty());
}

#[test]
fn parser_recovery_allows_later_independent_type_information() {
    let world = TestWorld::from_body("let broken: Int 1; let known = 42;");
    let contract = AnalysisContract::ordinary(Stage::Check).recovering(Stage::Parse, ["E0007"]);
    let checked = compose_types::fixture::check_fixture(&world, &contract).unwrap();
    assert_eq!(checked.reached(), Stage::Check);
    assert!(checked.report.is_some());
    assert_eq!(checked.frontend.stages[0].1[0].code.unwrap().code, "E0007");
    assert_eq!(world.name(world.entry_point()), "main.comp");
}

#[test]
fn legacy_source_evaluation_rejects_mismatched_world_snapshots() {
    let world = TestWorld::from_body("");
    let source =
        compose_syntax::Source::new(world.entry_point(), "fn main() -> Int { true }".into());
    let mut vm = Machine::new(&world);
    let result = crate::eval_source(&source, &mut vm);
    assert!(
        result
            .value
            .expect_err("snapshot mismatch")
            .iter()
            .any(|d| d.message.contains("snapshot"))
    );
    assert!(world.stdout().is_empty());
}
