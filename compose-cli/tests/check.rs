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
    let file = File::new("fn f() -> Vec<Int> { Vec::new() } fn main() { let n = f(); }");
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
        (
            "fn f() -> Bool { 4 } fn main() {}",
            "expected Bool, found Int",
        ),
        ("fn main() { let x = absent; }", "unresolved symbol"),
        (
            "fn f() -> Int { let x = ; } fn main() {}",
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
fn runtime_file_execution_uses_checked_main() {
    let output = File::new("fn main() { let text = \"hello\"; }").run("file");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn check_and_infer_render_generic_parameter_names() {
    let file = File::new("fn broken<T>(value: T) -> T { 5 } fn main() {}");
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
        fn main() {
        let mut words: Vec<String> = Vec::new();
        words.push("one");
        words.push("two");
        words.push("three");
        for (word in words) { let length: Int = word.len(); };
        let unit: () = while (false) { 5 };
        }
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

#[test]
fn declared_modules_run_through_main_and_unused_errors_prevent_startup() {
    let file = File::new("mod helper; use helper::value as read; fn main() { println(read()); }");
    let helper = file.0.parent().unwrap().join("helper.cmps");
    std::fs::write(&helper, "pub fn value() -> Int { 42 }").unwrap();
    let result = file.run("file");
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&result.stdout).replace("\r\n", "\n"),
        "42\n"
    );
    std::fs::write(
        &helper,
        "pub fn value() -> Int { 42 } fn unused() -> Int { true }",
    )
    .unwrap();
    for command in ["file", "check", "infer"] {
        let result = file.run(command);
        assert!(!result.status.success());
        assert!(result.stdout.is_empty());
        let errors = String::from_utf8_lossy(&result.stderr);
        assert!(errors.contains("helper.cmps"), "{errors}");
        assert!(errors.contains("expected Int, found Bool"), "{errors}");
    }
    std::fs::remove_file(helper).unwrap();
}

#[test]
fn normal_commands_require_main_and_reject_module_level_execution() {
    for source in [
        "println(\"not started\");",
        "fn other() {}",
        "fn main(x: Int) {}",
        "fn main() {} println(\"not started\");",
    ] {
        let file = File::new(source);
        for command in ["file", "check", "infer"] {
            let result = file.run(command);
            assert!(!result.status.success(), "{source}");
            assert!(result.stdout.is_empty());
        }
    }
}
