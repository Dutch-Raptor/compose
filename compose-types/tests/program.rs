use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_project::{ModuleGraph, Project, SourceStore};
use compose_syntax::{FileId, Source};
use compose_types::{FileCheckResult, check_program};
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};

static NEXT: AtomicU64 = AtomicU64::new(0);

struct Fixture {
    directory: PathBuf,
    graph: ModuleGraph,
    library: Library,
}
impl Fixture {
    fn new(files: &[(&str, &str)]) -> Self {
        let directory = std::env::temp_dir().join(format!(
            "compose-program-test-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir(&directory).unwrap();
        for (name, text) in files {
            let path = directory.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        let entry = directory.join("main.cmps");
        let project = Project::for_entry(&entry).unwrap();
        let graph = ModuleGraph::build(&project, &mut SourceStore::default(), &entry).unwrap();
        Self {
            directory,
            graph,
            library: Library::default(),
        }
    }
    fn check(&self) -> FileCheckResult {
        check_program(self, &self.graph).unwrap()
    }
    fn valid(&self) -> FileCheckResult {
        let report = self.check();
        assert!(report.is_valid(), "{:?}", report.source_diagnostics());
        report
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
impl Drop for Fixture {
    fn drop(&mut self) {
        assert!(
            self.directory
                .file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with("compose-program-test-")
        );
        std::fs::remove_dir_all(&self.directory).unwrap();
    }
}
impl World for Fixture {
    fn entry_point(&self) -> FileId {
        self.graph.modules[0].source.id()
    }
    fn source(&self, id: FileId) -> FileResult<Source> {
        self.graph
            .modules
            .iter()
            .find(|module| module.source.id() == id)
            .map(|module| module.source.clone())
            .ok_or_else(|| FileError::NotFound(id.path().0.clone()))
    }
    fn library(&self) -> &Library {
        &self.library
    }
    fn write(
        &self,
        _: &mut dyn FnMut(&mut dyn std::io::Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Err(std::io::Error::other(
            "program checking must not execute output",
        ))
    }
    fn read(
        &self,
        _: &mut dyn FnMut(&mut dyn std::io::Read) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Err(std::io::Error::other(
            "program checking must not execute input",
        ))
    }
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
    let root_id = fixture.entry_point();
    let symbol_at = |offset: usize| {
        report
            .resolution
            .expr_to_symbol
            .iter()
            .find_map(|(expr, symbol)| {
                let span = report.expression_ids.get_span(*expr)?;
                (span.id() == Some(root_id) && span.range()?.start == offset).then_some(*symbol)
            })
            .unwrap()
    };
    let count = symbol_at(root.find("as Count").unwrap() + 3);
    let again = symbol_at(root.find("as Again").unwrap() + 3);
    let local = symbol_at(root.find("as Local").unwrap() + 3);
    let counter = symbol_at(root.find("::Counter").unwrap() + 2);
    let symbols = &report.resolution.symbol_table;
    assert_ne!(count, counter);
    assert_eq!(symbols.get(count).unwrap().alias_of, Some(counter));
    assert_eq!(symbols.get(again).unwrap().alias_of, Some(count));
    assert_eq!(symbols.get(local).unwrap().alias_of, Some(count));
    assert_eq!(symbol_at(root.find("first: Count").unwrap() + 7), count);
    assert_eq!(symbols.canonical(again), counter);
    for (name, suffix) in [("counter", "counter.cmps"), ("folder", "folder/mod.cmps")] {
        let symbol = symbols.get(symbol_at(root.find(name).unwrap())).unwrap();
        let (file, range) = symbol.definition_location.as_ref().unwrap();
        assert!(
            file.path().as_path().ends_with(suffix),
            "module {name} points to {:?}, expected {suffix}",
            file.path()
        );
        assert_eq!(*range, 0..0);
    }
    assert!(
        symbols
            .get(symbol_at(root.find("inline").unwrap()))
            .unwrap()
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
    let symbols = &report.resolution.symbol_table;
    let program = report.resolution.program.as_ref().unwrap();
    let find = |name: &str| {
        symbols
            .iter()
            .find(|(_, symbol)| {
                symbol.name == name
                    && (program.symbols.contains(&symbol.symbol_id)
                        || program
                            .alias_symbols
                            .values()
                            .any(|id| *id == symbol.symbol_id))
            })
            .unwrap()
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
    let program = report.resolution.program.as_ref().unwrap();
    let actual = program
        .index
        .resolve_path(compose_project::ModuleId(0), &["helpers", "value"])
        .unwrap();
    let alias = program
        .index
        .resolve_path(compose_project::ModuleId(0), &["read"])
        .unwrap();
    assert_eq!(actual, alias);
    assert!(report.signatures.contains_key(&program.symbols[actual.0]));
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
    let program = report.resolution.program.as_ref().unwrap();
    assert!(matches!(
        program
            .index
            .resolve_path(compose_project::ModuleId(0), &["read"]),
        Err(compose_resolve::program::PathError::Ambiguous { .. })
    ));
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
    let program = report.resolution.program.as_ref().unwrap();
    let declaration = program
        .index
        .resolve_path(compose_project::ModuleId(0), &["a", "read"])
        .unwrap();
    assert_eq!(
        report
            .resolution
            .symbol_table
            .get(program.symbols[declaration.0])
            .unwrap()
            .documentation
            .as_deref(),
        Some("Reader docs.")
    );
}
