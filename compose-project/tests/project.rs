#![allow(
    clippy::unwrap_used,
    reason = "test setup and assertions abort immediately on unexpected I/O"
)]

use compose_project::{DiskFiles, ModuleGraph, ModuleNode, Project, SourceStore, TargetKind};

fn disk_sources() -> SourceStore {
    SourceStore::new(std::sync::Arc::new(DiskFiles))
}
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};

static NEXT: AtomicU64 = AtomicU64::new(0);

struct Fixture(PathBuf);
impl Fixture {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "compose-project-test-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir(&path).unwrap();
        Self(path.canonicalize().unwrap())
    }
    fn file(&self, name: &str, text: &str) -> PathBuf {
        let path = self.0.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, text).unwrap();
        path
    }
    fn project(&self) -> Project {
        Project::for_entry(&DiskFiles, &self.0.join("main.cmps")).unwrap()
    }
    fn graph(&self, sources: &mut SourceStore) -> ModuleGraph {
        ModuleGraph::build(&self.project(), sources, &self.0.join("main.cmps")).unwrap()
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        // This is exclusively the unique temporary fixture created by this test.
        assert!(
            self.0
                .file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with("compose-project-test-")
        );
        std::fs::remove_dir_all(&self.0).unwrap();
    }
}

fn module<'graph>(graph: &'graph ModuleGraph, name: &str) -> &'graph ModuleNode {
    graph
        .modules()
        .map(|(_, module)| module)
        .find(|module| module.name == name)
        .expect("named module should be discovered")
}

#[test]
fn discovers_conventional_targets_and_additional_roots() {
    let fixture = Fixture::new();
    fixture.file("compose.toml", "");
    fixture.file("main.cmps", "fn main() {}");
    fixture.file("examples/one.cmps", "fn main() {}");
    fixture.file("examples/two/main.cmps", "fn main() {}");
    fixture.file("examples/two/helper.cmps", "fn helper() {}");
    let extra = fixture.file("scratch.cmps", "fn main() {}");
    let project = fixture.project();
    let targets = project
        .targets(&DiskFiles, &[extra.clone(), extra])
        .unwrap();
    assert_eq!(targets.len(), 4);
    assert_eq!(
        targets
            .iter()
            .filter(|target| target.kind == TargetKind::Example)
            .count(),
        2
    );
    assert!(targets.windows(2).all(|pair| pair[0].entry < pair[1].entry));
}

#[test]
fn direct_file_boundary_and_package_ownership_are_independent_of_root() {
    let fixture = Fixture::new();
    let entry = fixture.file("examples/demo/main.cmps", "fn main() {}");
    assert_eq!(
        Project::for_entry(&DiskFiles, &entry).unwrap().boundary,
        entry.parent().unwrap()
    );
    fixture.file("compose.toml", "");
    assert_eq!(
        Project::for_entry(&DiskFiles, &entry).unwrap().boundary,
        fixture.0
    );
}

#[test]
fn rejects_nested_packages_even_when_not_imported() {
    let fixture = Fixture::new();
    fixture.file("compose.toml", "");
    fixture.file("main.cmps", "fn main() {}");
    let child = fixture.file("unused/compose.toml", "");
    assert!(Project::for_entry(&DiskFiles, &fixture.0.join("main.cmps")).is_err());
    assert!(Project::for_entry(&DiskFiles, &child.with_file_name("main.cmps")).is_err());
}

#[test]
fn rejects_outside_sources_and_configured_roots() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "fn main() {}");
    let outside = Fixture::new();
    let path = outside.file("main.cmps", "fn main() {}");
    let project = fixture.project();
    assert!(project.checked_path(&DiskFiles, &path).is_err());
    assert!(project.targets(&DiskFiles, &[path]).is_err());
    assert!(
        project
            .checked_path(&DiskFiles, &fixture.0.join("../outside.cmps"))
            .is_err()
    );
}

#[test]
fn graph_follows_only_declarations_and_correct_child_directories() {
    let fixture = Fixture::new();
    fixture.file(
        "main.cmps",
        "pub mod a; mod b; mod inline { mod inner; } fn main() {}",
    );
    fixture.file("a.cmps", "mod child;");
    fixture.file("a/child.cmps", "fn helper() {}");
    fixture.file("b/mod.cmps", "mod child;");
    fixture.file("b/child/mod.cmps", "fn helper() {}");
    fixture.file("inline/inner.cmps", "fn helper() {}");
    fixture.file("undeclared.cmps", "this is invalid");
    let graph = fixture.graph(&mut disk_sources());
    assert!(graph.diagnostics.is_empty(), "{:?}", graph.diagnostics);
    assert_eq!(graph.len(), 7);
    assert!(module(&graph, "a").public);
    assert!(
        !graph
            .modules()
            .map(|(_, module)| module)
            .any(|module| module.name == "undeclared")
    );
    assert_eq!(
        module(&graph, "inline").source.id(),
        graph.root().source.id()
    );
}

#[test]
fn missing_and_competing_module_files_are_diagnosed_and_tracked() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "mod missing; mod competing;");
    fixture.file("competing.cmps", "");
    fixture.file("competing/mod.cmps", "");
    let graph = fixture.graph(&mut disk_sources());
    assert_eq!(graph.diagnostics.len(), 2);
    assert!(graph.lookup_paths.contains(&fixture.0.join("missing.cmps")));
    assert!(
        graph
            .lookup_paths
            .contains(&fixture.0.join("missing/mod.cmps"))
    );
    assert!(
        graph
            .is_affected_by(&DiskFiles, &fixture.0.join("missing.cmps"))
            .unwrap()
    );
    assert!(
        !graph
            .is_affected_by(&DiskFiles, &fixture.0.join("unrelated.cmps"))
            .unwrap()
    );
    assert_eq!(graph.len(), 1);
}

#[test]
fn module_declarations_are_not_allowed_inside_executable_bodies() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "fn main() { mod local; } mod good {}");
    let graph = fixture.graph(&mut disk_sources());
    assert_eq!(graph.diagnostics.len(), 1);
    assert!(
        graph.diagnostics[0]
            .message
            .contains("only at module level")
    );
    assert_eq!(graph.len(), 2);
}

#[test]
fn overlay_revisions_and_close_reveal_current_disk() {
    let fixture = Fixture::new();
    let path = fixture.file("main.cmps", "fn disk() {}");
    let mut sources = disk_sources();
    let original = sources.load(&path).unwrap();
    let revision = sources
        .set_overlay(&path, "fn unsaved() {}".into())
        .unwrap();
    assert!(revision > original.revision);
    assert_eq!(
        sources
            .set_overlay(&path, "fn unsaved() {}".into())
            .unwrap(),
        revision
    );
    fixture.file("main.cmps", "fn changed() {}");
    sources.refresh(&path).unwrap();
    assert_eq!(
        sources.load(&path).unwrap().source.text(),
        "fn unsaved() {}"
    );
    sources.close_overlay(&path).unwrap();
    assert_eq!(
        sources.load(&path).unwrap().source.text(),
        "fn changed() {}"
    );
    assert_eq!(original.source.text(), "fn disk() {}");
}

#[test]
fn newly_created_overlay_can_satisfy_missing_module() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "mod new;");
    let mut sources = disk_sources();
    assert_eq!(fixture.graph(&mut sources).diagnostics.len(), 1);
    sources
        .set_overlay(&fixture.0.join("new.cmps"), "fn f() {}".into())
        .unwrap();
    let graph = fixture.graph(&mut sources);
    assert!(graph.diagnostics.is_empty());
    assert_eq!(graph.len(), 2);
    sources.close_overlay(&fixture.0.join("new.cmps")).unwrap();
    assert_eq!(fixture.graph(&mut sources).diagnostics.len(), 1);
    fixture.file("new.cmps", "fn saved() {}");
    assert!(fixture.graph(&mut sources).diagnostics.is_empty());
}

#[test]
fn shared_physical_source_is_allowed_in_multiple_targets() {
    let fixture = Fixture::new();
    fixture.file("compose.toml", "");
    fixture.file("main.cmps", "mod shared;");
    let second = fixture.file("second.cmps", "mod shared;");
    fixture.file("shared.cmps", "fn shared() {}");
    let mut sources = disk_sources();
    let first = fixture.graph(&mut sources);
    let other = ModuleGraph::build(&fixture.project(), &mut sources, &second).unwrap();
    assert!(first.diagnostics.is_empty());
    assert!(other.diagnostics.is_empty());
    assert_eq!(
        module(&first, "shared").source.id(),
        module(&other, "shared").source.id()
    );
    assert_eq!(
        module(&first, "shared").revision,
        module(&other, "shared").revision
    );
}

#[test]
fn duplicate_modules_are_diagnosed() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "mod same {} mod same {}");
    let graph = fixture.graph(&mut disk_sources());
    assert_eq!(graph.diagnostics.len(), 1);
    assert!(graph.diagnostics[0].message.contains("duplicate module"));
}

#[test]
fn all_module_forms_reject_top_level_execution_but_accept_function_bodies() {
    let fixture = Fixture::new();
    fixture.file(
        "main.cmps",
        "let x = 1; println(x); mod child; mod inline { 4; } fn main() { let x = 1; println(x); }",
    );
    fixture.file("child.cmps", "if true {} fn helper() { return; }");
    let graph = fixture.graph(&mut disk_sources());
    assert!(graph.diagnostics.len() >= 4, "{:?}", graph.diagnostics);
    assert!(
        graph
            .diagnostics
            .iter()
            .all(|diagnostic| diagnostic.message.contains("items only"))
    );
    assert_eq!(graph.len(), 3);
}

#[test]
fn import_declarations_are_items_not_top_level_execution() {
    let fixture = Fixture::new();
    fixture.file(
        "main.cmps",
        "use root::child::helper; mod child; fn main() {}",
    );
    fixture.file("child.cmps", "pub fn helper() {}");
    let graph = fixture.graph(&mut disk_sources());
    assert!(graph.diagnostics.is_empty(), "{:?}", graph.diagnostics);
}

fn link_file(target: &Path, link: &Path) -> std::io::Result<()> {
    #[cfg(windows)]
    {
        std::os::windows::fs::symlink_file(target, link)
    }
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(target, link)
    }
}

#[test]
fn canonical_paths_reject_external_module_symlinks() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "mod escape;");
    let outside = Fixture::new();
    let target = outside.file("target.cmps", "fn f() {}");
    let link = link_file(&target, &fixture.0.join("escape.cmps"));
    if let Err(error) = &link
        && (error.kind() == std::io::ErrorKind::PermissionDenied
            || error.raw_os_error() == Some(1314))
    {
        return;
    }
    assert!(link.is_ok(), "cannot create test symlink: {link:?}");
    let graph = fixture.graph(&mut disk_sources());
    assert!(
        graph
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.message.contains("escapes project boundary"))
    );
    assert_eq!(graph.len(), 1);
}

#[cfg(windows)]
#[test]
fn canonical_paths_reject_directory_junction_escape_without_symlink_privileges() {
    let fixture = Fixture::new();
    fixture.file("main.cmps", "mod escape;");
    let outside = Fixture::new();
    outside.file("mod.cmps", "fn f() {}");
    let status = std::process::Command::new("cmd")
        .args(["/C", "mklink", "/J"])
        .arg(fixture.0.join("escape"))
        .arg(&outside.0)
        .output()
        .unwrap();
    assert!(
        status.status.success(),
        "{}",
        String::from_utf8_lossy(&status.stderr)
    );
    let graph = fixture.graph(&mut disk_sources());
    assert!(
        graph
            .diagnostics
            .iter()
            .any(|diagnostic| diagnostic.message.contains("escapes project boundary"))
    );
    assert_eq!(graph.len(), 1);
}
