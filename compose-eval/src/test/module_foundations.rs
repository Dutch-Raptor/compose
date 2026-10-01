use super::*;

#[test]
fn unlinked_module_items_cannot_be_silently_skipped_or_execute_prior_output() {
    for text in [
        "print(\"must not run\"); mod child;",
        "print(\"must not run\"); use root::child;",
        "print(\"must not run\"); fn deferred() { mod child; }",
    ] {
        let world = TestWorld::from_str(text);
        let mut vm = Machine::new(&world);
        let result = crate::eval_source(&world.entrypoint_src(), &mut vm);
        let errors = result.value.expect_err("unlinked items must fail");
        assert!(
            errors
                .iter()
                .any(|error| error.message.contains("require program linking"))
        );
        assert!(world.stdout.lock().unwrap().is_empty());
    }
}
