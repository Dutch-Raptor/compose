use std::path::PathBuf;
use std::process::{Command, Output};
use std::sync::atomic::{AtomicU64, Ordering};

struct File(PathBuf);
impl File {
    fn new(text: &str) -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let dir = std::env::temp_dir().join(format!(
            "compose-check-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        std::fs::create_dir_all(&dir).expect("create fixture directory");
        let path = dir.join("input.cmps");
        std::fs::write(&path, text).expect("write fixture");
        Self(path)
    }
    fn run(&self, command: &str) -> Output {
        Command::new(env!("CARGO_BIN_EXE_compose"))
            .current_dir(self.0.parent().expect("fixture directory"))
            .args([command, "input.cmps"])
            .output()
            .expect("run compose")
    }
}
impl Drop for File {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
        let _ = std::fs::remove_dir(self.0.parent().expect("fixture directory"));
    }
}
#[test]
fn check_and_infer_share_the_pipeline_and_handle_relative_files() {
    let file = File::new("fn f() -> Vec<Int> { Vec::new() } let n = f();");
    let check = file.run("check");
    assert!(
        check.status.success(),
        "{}",
        String::from_utf8_lossy(&check.stderr)
    );
    assert!(check.stdout.is_empty());
    assert!(check.stderr.is_empty());
    let infer = file.run("infer");
    assert!(
        infer.status.success(),
        "{}",
        String::from_utf8_lossy(&infer.stderr)
    );
    assert!(String::from_utf8_lossy(&infer.stderr).contains("Vec<Int>"));
}
#[test]
fn check_reports_errors_once_and_returns_failure() {
    for (text, expected) in [
        ("fn f() -> Bool { 4 }", "expected Bool, found Int"),
        ("let x = absent;", "unresolved symbol"),
        (
            "fn f() -> Int { let x = ; }",
            "expected the start of an expression",
        ),
    ] {
        let output = File::new(text).run("check");
        assert!(!output.status.success());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(stderr.matches(expected).count(), 1, "{stderr}");
        assert!(!stderr.contains("panicked"), "{stderr}");
    }
}
#[test]
fn runtime_file_execution_is_independent_of_the_initial_static_subset() {
    let output = File::new("let text = \"hello\";").run("file");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn check_and_infer_render_generic_parameter_names() {
    let file = File::new("fn broken<T>(value: T) -> T { 5 }");
    for command in ["check", "infer"] {
        let output = file.run(command);
        assert!(!output.status.success());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("expected T, found Int"), "{stderr}");
        assert!(!stderr.contains("SymbolId("), "{stderr}");
        if command == "infer" {
            assert!(stderr.contains("type `T`"), "{stderr}");
        }
    }
}

#[test]
fn expanded_checked_surface_also_executes() {
    let file = File::new(
        r#"
        let mut words: Vec<String> = Vec::new();
        words.push("one");
        words.push("two");
        words.push("three");
        for (word in words) { let length: Int = word.len(); };
        let unit: () = while (false) { 5 };
    "#,
    );
    for command in ["check", "file"] {
        let result = file.run(command);
        assert!(
            result.status.success(),
            "{command}: {}",
            String::from_utf8_lossy(&result.stderr)
        );
    }
}
