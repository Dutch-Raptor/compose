//! Source fixtures that enforce the complete checked-source-to-portable-HIR contract.

use compose_ir::{emit, hir, print, verify::verify_hir};
use compose_types::{CheckedProgram, check_checked_program};

/// Checks source without accepting recovery output or suppressing diagnostics.
pub(super) fn checked(source: &str) -> CheckedProgram {
    let world = compose_test_support::TestWorld::builder()
        .entrypoint("main.cmps", source)
        .build()
        .expect("source fixture configuration");
    check_checked_program(&world, world.graph.clone())
        .expect("source fixture exists")
        .unwrap_or_else(|invalid| {
            panic!(
                "source fixture failed checking:\n{source}\n{:?}",
                invalid.report().source_diagnostics()
            )
        })
}

/// Emits supported source, verifies both sides of JSON interchange, and preserves its printed form.
pub(super) fn program(source: &str) -> hir::Program {
    let checked = checked(source);
    let emitted = emit::emit(&emit::Input::new(&checked))
        .unwrap_or_else(|error| panic!("source fixture failed emission:\n{source}\n{error:?}"));
    verify_hir(&emitted).expect("emitted HIR verifies");
    let serialized = serde_json::to_string(&emitted).expect("HIR serializes");
    let restored: hir::Program = serde_json::from_str(&serialized).expect("HIR deserializes");
    verify_hir(&restored).expect("deserialized HIR verifies");
    assert_eq!(
        serde_json::to_value(&emitted).expect("emitted HIR serializes"),
        serde_json::to_value(&restored).expect("restored HIR serializes"),
        "HIR interchange preserves all retained facts",
    );
    assert_eq!(
        print::hir(&emitted).to_string(),
        print::hir(&restored).to_string(),
        "HIR interchange preserves its textual form"
    );
    restored
}
