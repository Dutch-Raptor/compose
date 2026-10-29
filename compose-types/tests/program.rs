use compose_library::World;
use compose_resolve::{ProgramResolution, Symbol, SymbolId};
use compose_test_support::TestWorld;
use compose_types::{FileCheckResult, check_checked_program, check_program};
struct Fixture(TestWorld);
impl std::ops::Deref for Fixture {
    type Target = TestWorld;
    fn deref(&self) -> &TestWorld {
        &self.0
    }
}
impl Fixture {
    fn new(files: &[(&str, &str)]) -> Self {
        let entry = files
            .iter()
            .find(|(path, _)| *path == "main.cmps")
            .expect("explicit main fixture");
        let mut builder = TestWorld::builder().entrypoint(entry.0, entry.1);
        for (path, text) in files {
            if *path != entry.0 {
                builder = builder.file(*path, *text);
            }
        }
        Self(builder.build().expect("fixture"))
    }
    fn check(&self) -> FileCheckResult {
        check_program(&self.0, &self.graph).expect("fixture source")
    }
    fn valid(&self) -> FileCheckResult {
        let report = self.check();
        assert!(report.is_valid(), "{:?}", report.source_diagnostics());
        report
    }

    const fn program(report: &FileCheckResult) -> &ProgramResolution {
        report
            .source()
            .resolution()
            .program()
            .as_ref()
            .expect("program fixture was linked")
    }

    fn symbol_at_marker(
        &self,
        report: &FileCheckResult,
        source: &str,
        marker: &str,
        within_marker: usize,
    ) -> SymbolId {
        let offset = source.find(marker).expect("fixture marker") + within_marker;
        report
            .source()
            .resolution()
            .expr_to_symbol()
            .iter()
            .find_map(|(expression, symbol)| {
                let span = report.source().expression_ids().get_span(*expression)?;
                (span.id() == Some(self.entry_point()) && span.range()?.start == offset)
                    .then_some(*symbol)
            })
            .expect("resolved symbol at fixture marker")
    }

    fn symbol(report: &FileCheckResult, id: SymbolId) -> &Symbol {
        report
            .source()
            .resolution()
            .symbol_table()
            .get(id)
            .expect("fixture symbol")
    }
}

#[test]
fn standard_conversion_prelude_is_available_in_every_child_module() {
    Fixture::new(&[
        (
            "main.cmps",
            "mod child; fn main() { let number:Int = child::identity(); }",
        ),
        ("child.cmps", "pub fn identity() -> Int { 7.into() }"),
    ])
    .valid();
}
#[test]
fn aliases_have_binding_identity_and_modules_have_source_destinations() {
    let root = "mod counter; mod folder; mod inline {} use counter::Counter as Count; use Count as Again; fn main() { let first: Count = Count {}; let second: Again = Again {}; if (true) { let local: Local = Local {}; use Count as Local; }; }";
    let fixture = Fixture::new(&[
        ("main.cmps", root),
        ("counter.cmps", "pub class Counter {}"),
        ("folder/mod.cmps", ""),
    ]);
    let report = fixture.valid();
    let count = fixture.symbol_at_marker(&report, root, "as Count", 3);
    let again = fixture.symbol_at_marker(&report, root, "as Again", 3);
    let local = fixture.symbol_at_marker(&report, root, "as Local", 3);
    let counter = fixture.symbol_at_marker(&report, root, "::Counter", 2);
    let symbols = report.source().resolution().symbol_table();
    assert_ne!(count, counter);
    assert_eq!(Fixture::symbol(&report, count).alias_of, Some(counter));
    assert_eq!(Fixture::symbol(&report, again).alias_of, Some(count));
    assert_eq!(Fixture::symbol(&report, local).alias_of, Some(count));
    assert_eq!(
        fixture.symbol_at_marker(&report, root, "first: Count", 7),
        count
    );
    assert_eq!(symbols.canonical(again), counter);
    for (name, suffix) in [("counter", "counter.cmps"), ("folder", "folder/mod.cmps")] {
        let id = fixture.symbol_at_marker(&report, root, name, 0);
        let symbol = Fixture::symbol(&report, id);
        let (file, range) = symbol
            .definition_location
            .as_ref()
            .expect("external module destination");
        assert!(
            file.path().as_path().ends_with(suffix),
            "module {name} points to {:?}, expected {suffix}",
            file.path()
        );
        assert_eq!(*range, 0..0);
    }
    assert!(
        Fixture::symbol(
            &report,
            fixture.symbol_at_marker(&report, root, "inline", 0)
        )
        .definition_location
        .is_none()
    );
}

#[test]
fn reexport_aliases_and_module_aliases_retain_target_links() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod definitions; mod facade; use facade::Renamed as Final; use definitions as Models; fn main() { let value: Final = Final {}; let other: Models::Item = value; }",
        ),
        ("definitions.cmps", "pub class Item {}"),
        ("facade.cmps", "pub use root::definitions::Item as Renamed;"),
    ]);
    let report = fixture.valid();
    let symbols = report.source().resolution().symbol_table();
    let program = Fixture::program(&report);
    let find = |name: &str| {
        symbols
            .iter()
            .find(|(_, symbol)| {
                symbol.name == name
                    && (program.contains_symbol(symbol.symbol_id)
                        || program
                            .alias_symbols()
                            .values()
                            .any(|id| *id == symbol.symbol_id))
            })
            .expect("named fixture symbol")
            .1
    };
    let final_alias = find("Final");
    let renamed = find("Renamed");
    let item = find("Item");
    assert_eq!(final_alias.alias_of, Some(renamed.symbol_id));
    assert_eq!(renamed.alias_of, Some(item.symbol_id));
    let models = find("Models");
    assert_eq!(
        symbols.canonical(models.symbol_id),
        find("definitions").symbol_id
    );
    assert!(models.definition_location.is_none());
}

#[test]
fn module_calls_and_import_aliases_share_one_checked_signature() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod helpers; use helpers::value as read; fn main() { let first: Int = helpers::value(); let second: Int = read(); println(first, second); }",
        ),
        ("helpers.cmps", "pub fn value() -> Int { 4 }"),
    ]);
    let report = fixture.valid();
    let program = Fixture::program(&report);
    let actual = program
        .index()
        .resolve_path(fixture.graph.root_id(), &["helpers", "value"])
        .expect("helper declaration");
    let alias = program
        .index()
        .resolve_path(fixture.graph.root_id(), &["read"])
        .expect("helper alias");
    assert_eq!(actual, alias);
    let function = report
        .source()
        .resolution()
        .symbol_table()
        .function_id(program.symbol(actual))
        .expect("resolved callable");
    assert!(report.declarations().signatures().contains_key(&function));
    let alias_symbol = *report
        .source()
        .resolution()
        .symbol_table()
        .iter()
        .find(|(_, symbol)| symbol.name.as_str() == "read" && symbol.alias_of.is_some())
        .expect("import alias")
        .0;
    let alias_function = report
        .source()
        .resolution()
        .symbol_table()
        .function_id(alias_symbol)
        .expect("callable alias");
    let declaration = report
        .function(alias_function)
        .expect("canonical declaration");
    assert_eq!(declaration.symbol.id(), function);
    assert!(std::ptr::eq(
        declaration.signature,
        std::ptr::from_ref(&report.declarations().signatures()[&function])
    ));
}

#[test]
fn declarations_and_imports_can_form_legitimate_mutual_recursion() {
    Fixture::new(&[
        (
            "main.cmps",
            "mod a; mod b; fn main() { println(a::first()); }",
        ),
        (
            "a.cmps",
            "use root::b::second; pub fn first() -> Int { second() }",
        ),
        (
            "b/mod.cmps",
            "use root::a::first; pub fn second() -> Int { first() }",
        ),
    ])
    .valid();
}

#[test]
fn block_imports_are_hoisted_and_do_not_leak_outward() {
    Fixture::new(&[
        (
            "main.cmps",
            "mod a; fn main() { { println(local()); use root::a::value as local; }; }",
        ),
        ("a.cmps", "pub fn value() -> Int { 3 }"),
    ])
    .valid();
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod a; fn main() { { use root::a::value as local; }; local(); }",
        ),
        ("a.cmps", "pub fn value() -> Int { 3 }"),
    ]);
    assert!(
        fixture
            .check()
            .source_diagnostics()
            .iter()
            .any(|error| error.message.contains("unresolved symbol `local`"))
    );
}

#[test]
fn aliases_and_reexports_do_not_duplicate_nominal_class_identity() {
    Fixture::new(&[
        ("main.cmps", "mod internal; pub use internal::Item as PublicItem; fn take(x: PublicItem) {} fn main() { let x: internal::Item = internal::Item { value: 3 }; take(x); }"),
        ("internal.cmps", "pub class Item { pub value: Int }"),
    ]).valid();
}

#[test]
fn same_class_name_in_different_modules_has_distinct_nominal_identity() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod a; mod b; fn take(x: a::Item) {} fn main() { take(b::Item { value: 3 }); }",
        ),
        ("a.cmps", "pub class Item { pub value: Int }"),
        ("b.cmps", "pub class Item { pub value: Int }"),
    ]);
    let report = fixture.check();
    assert!(!report.is_valid());
    assert!(
        report
            .source_diagnostics()
            .iter()
            .any(|error| error.message.contains("root::a::Item")
                && error.message.contains("root::b::Item")),
        "{:?}",
        report.source_diagnostics()
    );
}

#[test]
fn module_private_items_are_visible_to_descendants_but_not_siblings() {
    Fixture::new(&[
        ("main.cmps", "mod a; fn main() {}"),
        ("a.cmps", "fn secret() -> Int { 1 } mod child;"),
        ("a/child.cmps", "fn read() -> Int { super::secret() }"),
    ])
    .valid();
    let fixture = Fixture::new(&[
        ("main.cmps", "mod a; mod b; fn main() {}"),
        ("a.cmps", "fn secret() -> Int { 1 }"),
        ("b.cmps", "fn read() -> Int { root::a::secret() }"),
    ]);
    assert!(
        fixture
            .check()
            .source_diagnostics()
            .iter()
            .any(|error| error.message.contains("private"))
    );
}

#[test]
fn pub_use_cannot_widen_private_declaration_and_cycles_are_errors() {
    for root in [
        "mod a; pub use a::secret; fn main() {}",
        "use y as x; use x as y; fn main() {}",
        "use super::outside; fn main() {}",
        "fn main() { pub use root::main as entry; }",
    ] {
        let fixture = Fixture::new(&[("main.cmps", root), ("a.cmps", "fn secret() {}")]);
        assert!(!fixture.check().is_valid(), "{root}");
    }
}

#[test]
fn unused_declared_modules_are_checked_and_program_top_level_execution_fails() {
    for broken in [
        "fn bad() -> Int { true }",
        "println(\"not executed\");",
        "fn bad( {}",
    ] {
        let fixture = Fixture::new(&[
            ("main.cmps", "mod unused; fn main() {}"),
            ("unused.cmps", broken),
        ]);
        assert!(!fixture.check().is_valid(), "{broken}");
    }
}

#[test]
fn entrypoint_signature_rules_and_omitted_unit_results() {
    Fixture::new(&[("main.cmps", "fn main() {}")]).valid();
    Fixture::new(&[("main.cmps", "fn main() -> ! { panic(\"stop\"); }")]).valid();
    Fixture::new(&[(
        "main.cmps",
        "mod child { fn main(x: Int) -> Int { x } } fn main() {}",
    )])
    .valid();
    for invalid in [
        "fn other() {}",
        "fn main(x: Int) {}",
        "fn main<T>() {}",
        "fn main() -> Int { 3 }",
        "fn main() {} fn main() {}",
    ] {
        let fixture = Fixture::new(&[("main.cmps", invalid)]);
        assert!(!fixture.check().is_valid(), "{invalid}");
    }
}

#[test]
fn inherent_implementations_stay_in_the_exact_defining_module() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod a; use a::Item; impl Item { fn extra(self) {} } fn main() {}",
        ),
        ("a.cmps", "pub class Item { pub value: Int }"),
    ]);
    assert!(
        fixture
            .check()
            .source_diagnostics()
            .iter()
            .any(|error| error.message.contains("defining module"))
    );
}

#[test]
fn private_fields_and_methods_are_module_private_including_descendants() {
    Fixture::new(&[
        ("main.cmps", "mod a; fn main() {}"),
        ("a.cmps", "pub class Item { value: Int } impl Item { fn read(self) -> Int { self.value } } mod child;"),
        ("a/child.cmps", "fn read(x: super::Item) -> Int { x.read() + x.value } fn make() -> super::Item { super::Item { value: 1 } }"),
    ]).valid();
    for expression in ["x.value", "x.read()", "root::a::Item { value: 1 }.value"] {
        let body = format!("fn read(x: root::a::Item) -> Int {{ {expression} }}");
        let fixture = Fixture::new(&[
            ("main.cmps", "mod a; mod b; fn main() {}"),
            (
                "a.cmps",
                "pub class Item { value: Int } impl Item { fn read(self) -> Int { self.value } }",
            ),
            ("b.cmps", &body),
        ]);
        let report = fixture.check();
        assert!(
            report
                .source_diagnostics()
                .iter()
                .any(|error| error.message.contains("member is private")),
            "{:?}",
            report.source_diagnostics()
        );
    }
}

#[test]
fn interface_coherence_is_package_wide() {
    Fixture::new(&[
        (
            "main.cmps",
            "mod contracts; mod implementations; fn main() {}",
        ),
        (
            "contracts.cmps",
            "pub interface Count { fn count(self) -> Int; }",
        ),
        (
            "implementations.cmps",
            "impl root::contracts::Count for Int { fn count(self) -> Int { 3 } }",
        ),
    ])
    .valid();
}

#[test]
fn conflicting_imports_have_no_order_dependent_export_winner() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod a; mod b; use a::read; use b::read; fn main() {}",
        ),
        ("a.cmps", "pub fn read() -> Int { 1 }"),
        ("b.cmps", "pub fn read() -> Int { 2 }"),
    ]);
    let report = fixture.check();
    assert!(!report.is_valid());
    let program = Fixture::program(&report);
    assert!(matches!(
        program
            .index()
            .resolve_path(fixture.graph.root_id(), &["read"]),
        Err(compose_resolve::program::PathError::Ambiguous { .. })
    ));
}

#[test]
fn ordinary_imports_do_not_activate_extension_members() {
    let fixture = Fixture::new(&[
        (
            "main.cmps",
            "mod tools; use tools::StringDefault; fn main() { let value: Int = \"4\".or(0); }",
        ),
        (
            "tools.cmps",
            "pub extension StringDefault for String { pub fn or<T>(self, value: T) -> T { value } } pub fn inside() -> Int { \"4\".or(0) }",
        ),
    ]);

    assert!(!fixture.check().is_valid());
}

#[test]
fn source_docs_and_relative_paths_survive_program_resolution() {
    let fixture = Fixture::new(&[
        ("main.cmps", "mod a; fn main() {}"),
        (
            "a.cmps",
            "/// Reader docs.\npub fn read() -> Int { 1 } mod b { mod c { fn nested() -> Int { super::super::read() } } }",
        ),
    ]);
    let report = fixture.valid();
    let program = Fixture::program(&report);
    let declaration = program
        .index()
        .resolve_path(fixture.graph.root_id(), &["a", "read"])
        .expect("documented declaration");
    assert_eq!(
        report
            .source()
            .resolution()
            .symbol_table()
            .get(program.symbol(declaration))
            .expect("documented symbol")
            .documentation
            .as_deref(),
        Some("Reader docs.")
    );
}

#[test]
fn checked_program_is_available_only_for_a_valid_owned_snapshot() {
    let valid = Fixture::new(&[("main.cmps", "fn main() {}")]);
    let source_revision = valid.graph.source_revision;
    let checked =
        check_checked_program(&*valid, valid.graph.clone()).expect("valid fixture source");
    let Ok(checked) = checked else {
        unreachable!("valid fixture must cross the lowering seam");
    };
    assert_eq!(checked.graph().source_revision, source_revision);
    assert!(checked.report().is_valid());

    let invalid = Fixture::new(&[("main.cmps", "fn main() { let value: Bool = 1; }")]);
    let rejected =
        check_checked_program(&*invalid, invalid.graph.clone()).expect("invalid fixture source");
    let Err(rejected) = rejected else {
        unreachable!("invalid fixture must remain recovering analysis output");
    };
    assert!(!rejected.report().is_valid());
    assert_eq!(
        rejected.graph().source_revision,
        invalid.graph.source_revision
    );
}
