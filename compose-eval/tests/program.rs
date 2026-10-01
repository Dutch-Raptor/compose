use compose_eval::{Machine, eval_program};
use compose_library::diag::{FileError, FileResult};
use compose_library::{Library, World};
use compose_project::{ModuleGraph, Project, SourceStore};
use compose_syntax::{FileId, Source};
use std::path::PathBuf;
use std::sync::{
    Mutex,
    atomic::{AtomicU64, Ordering},
};

struct Fixture {
    directory: PathBuf,
    graph: ModuleGraph,
    library: Library,
    output: Mutex<Vec<u8>>,
}
impl Fixture {
    fn new(files: &[(&str, &str)]) -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let directory = std::env::temp_dir().join(format!(
            "compose-runtime-program-{}-{}",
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
            output: Mutex::new(vec![]),
        }
    }
    fn run(
        &self,
    ) -> compose_library::diag::Warned<compose_library::diag::SourceResult<compose_library::Value>>
    {
        eval_program(&self.graph, &mut Machine::new(self))
    }
    fn valid(&self, output: &str) {
        let result = self.run();
        assert!(result.value.is_ok(), "{:?}", result.value);
        assert_eq!(
            String::from_utf8(self.output.lock().unwrap().clone())
                .unwrap()
                .replace("\r\n", "\n"),
            output
        );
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
        f: &mut dyn FnMut(&mut dyn std::io::Write) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        f(&mut *self.output.lock().unwrap())
    }
    fn read(
        &self,
        _: &mut dyn FnMut(&mut dyn std::io::Read) -> std::io::Result<()>,
    ) -> std::io::Result<()> {
        Err(std::io::Error::other("unexpected input"))
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        assert!(
            self.directory
                .file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with("compose-runtime-program-")
        );
        std::fs::remove_dir_all(&self.directory).unwrap();
    }
}

#[test]
fn linked_calls_imports_and_recursion_execute_only_main() {
    Fixture::new(&[
        ("main.cmps", "mod a; mod b; use a::value as read; fn main() { println(read()); println(b::value()); { println(local()); use a::value as local; } }"),
        ("a.cmps", "pub fn value() -> Int { root::b::base() }"),
        ("b.cmps", "pub fn base() -> Int { 4 } pub fn value() -> Int { root::a::value() + 1 }"),
    ]).valid("4\n5\n4\n");
}

#[test]
fn lambda_keeps_local_snapshots_and_uses_static_module_paths() {
    Fixture::new(&[
        ("main.cmps", "mod a; fn main() { let mut n = 2; let f = { => n + a::value() }; n = 8; println(f()); }"),
        ("a.cmps", "pub fn value() -> Int { 3 }"),
    ]).valid("5\n");
}

#[test]
fn classes_and_descendant_private_methods_preserve_home_identity() {
    Fixture::new(&[
        ("main.cmps", "mod a; mod b; fn main() { println(a::child::read()); println(b::read()); }"),
        ("a.cmps", "class Item { value: Int } impl Item { fn read(self) -> Int { self.value } } pub mod child;"),
        ("a/child.cmps", "pub fn read() -> Int { super::Item { value: 4 }.read() }"),
        ("b.cmps", "class Item { value: Int } impl Item { fn read(self) -> Int { self.value + 1 } } pub fn read() -> Int { Item { value: 4 }.read() }"),
    ]).valid("4\n5\n");
}

#[test]
fn package_interface_witnesses_are_linked_before_startup() {
    Fixture::new(&[
        ("main.cmps", "mod contract; mod implementation; fn consume(x: contract::Count) -> Int { x.count() } fn main() { println(consume(7)); }"),
        ("contract.cmps", "pub interface Count { fn count(self) -> Int; }"),
        ("implementation.cmps", "impl root::contract::Count for Int { fn count(self) -> Int { self + 1 } }"),
    ]).valid("8\n");
}

#[test]
fn associated_self_and_reexports_use_the_original_class() {
    Fixture::new(&[
        ("main.cmps", "mod a; use a::renamed as Item; fn main() { println(Item::make().read()); }"),
        ("a.cmps", "mod inner { pub class Item { value: Int } impl Item { pub fn make() -> Self { Self { value: 9 } } pub fn read(self) -> Int { self.value } } } pub use inner::Item as renamed;"),
    ]).valid("9\n");
}

#[test]
fn mutually_recursive_module_functions_and_named_defaults_work() {
    Fixture::new(&[
        ("main.cmps", "mod even; mod odd; fn main() { println(even::test()); println(odd::test(true)); }"),
        ("even.cmps", "pub fn test(active: Bool = true) -> Bool { if (active) { root::odd::test(false) } else { false } }"),
        ("odd.cmps", "pub fn test(active: Bool) -> Bool { if (active) { root::even::test(active: false) } else { true } }"),
    ]).valid("true\nfalse\n");
}

#[test]
fn invalid_unused_modules_prevent_all_output() {
    for broken in [
        "fn broken() -> Int { true }",
        "println(\"loaded\");",
        "fn broken( {}",
    ] {
        let fixture = Fixture::new(&[
            (
                "main.cmps",
                "mod unused; fn main() { println(\"started\"); }",
            ),
            ("unused.cmps", broken),
        ]);
        assert!(fixture.run().value.is_err());
        assert!(fixture.output.lock().unwrap().is_empty());
    }
}

#[test]
fn panic_diagnostic_and_call_trace_keep_cross_module_files() {
    let fixture = Fixture::new(&[
        ("main.cmps", "mod a; fn main() -> ! { a::stop(); }"),
        ("a.cmps", "pub fn stop() -> ! { panic(\"stop here\"); }"),
    ]);
    let errors = fixture.run().value.unwrap_err();
    let error = errors
        .iter()
        .find(|error| error.message.contains("stop here"))
        .unwrap();
    assert_eq!(error.span.id(), Some(fixture.graph.modules[1].source.id()));
    assert!(format!("{error:?}").contains("Call"));
}
