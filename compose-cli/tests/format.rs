use std::io::Write;
use std::path::PathBuf;
use std::process::{Command, Output, Stdio};

struct Fixture(PathBuf);
impl Fixture {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "compose-fmt-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .expect("clock")
                .as_nanos()
        ));
        std::fs::create_dir(&path).expect("fixture directory");
        Self(path.canonicalize().expect("absolute fixture path"))
    }
    fn write(&self, path: &str, text: &str) {
        let path = self.0.join(path);
        std::fs::create_dir_all(path.parent().expect("parent")).expect("directories");
        std::fs::write(path, text).expect("write source");
    }
    fn read(&self, path: &str) -> String {
        std::fs::read_to_string(self.0.join(path)).expect("source")
    }
    fn command(&self) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_compose"));
        command.current_dir(&self.0).arg("fmt");
        command
    }
    fn run(&self, args: &[&str]) -> Output {
        self.command().args(args).output().expect("run formatter")
    }
    fn stdin(&self, args: &[&str], input: &str) -> Output {
        let mut child = self
            .command()
            .args(args)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("formatter");
        child
            .stdin
            .take()
            .expect("stdin")
            .write_all(input.as_bytes())
            .expect("write stdin");
        child.wait_with_output().expect("output")
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        assert!(
            self.0
                .starts_with(std::env::temp_dir().canonicalize().expect("temporary root"))
        );
        let _ = std::fs::remove_dir_all(&self.0);
    }
}
fn success(output: &Output) {
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn package_formats_disconnected_sources_and_skips_exclusions() {
    let fixture = Fixture::new();
    fixture.write("compose.toml", "");
    fixture.write("main.cmps", "fn main(){absent();}");
    fixture.write("unused/file.cmps", "fn main(){let x=1;}");
    for path in [
        "nested/compose.toml",
        "nested/a.cmps",
        ".hidden/a.cmps",
        "target/a.cmps",
        "build/a.cmps",
        "dist/a.cmps",
        "generated/a.cmps",
    ] {
        fixture.write(
            path,
            if path.ends_with("toml") {
                ""
            } else {
                "fn main(){let untouched=2;}"
            },
        );
    }
    let output = fixture.run(&[]);
    success(&output);
    assert!(output.stdout.is_empty());
    assert_eq!(
        fixture.read("unused/file.cmps"),
        "fn main() {\n    let x = 1;\n}\n"
    );
    assert!(fixture.read("main.cmps").contains("    absent();\n"));
    for path in [
        "nested/a.cmps",
        ".hidden/a.cmps",
        "target/a.cmps",
        "build/a.cmps",
        "dist/a.cmps",
        "generated/a.cmps",
    ] {
        assert_eq!(fixture.read(path), "fn main(){let untouched=2;}", "{path}");
    }
    success(&fixture.run(&["target/a.cmps"]));
    assert_eq!(
        fixture.read("target/a.cmps"),
        "fn main() {\n    let untouched = 2;\n}\n"
    );
}

#[test]
fn check_mode_never_writes_and_noop_preserves_timestamp() {
    let fixture = Fixture::new();
    fixture.write("input.cmps", "fn main(){let x=1;}");
    let output = fixture.run(&["input.cmps", "--check"]);
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stdout).contains("input.cmps"));
    assert_eq!(fixture.read("input.cmps"), "fn main(){let x=1;}");
    success(&fixture.run(&["input.cmps"]));
    let before = std::fs::metadata(fixture.0.join("input.cmps"))
        .expect("metadata")
        .modified()
        .expect("time");
    success(&fixture.run(&["input.cmps"]));
    assert_eq!(
        std::fs::metadata(fixture.0.join("input.cmps"))
            .expect("metadata")
            .modified()
            .expect("time"),
        before
    );
    let output = fixture.run(&["input.cmps", "--check"]);
    success(&output);
    assert!(output.stdout.is_empty());
}

#[test]
fn failures_leave_bad_files_unchanged_and_continue_valid_files() {
    let fixture = Fixture::new();
    fixture.write("bad.cmps", "fn broken( {");
    fixture.write("directive.cmps", "// fmt: on\nfn main(){let x=1;}");
    fixture.write("good.cmps", "fn main(){let x=1;}");
    let output = fixture.run(&["bad.cmps", "directive.cmps", "good.cmps", "missing.cmps"]);
    assert!(!output.status.success());
    assert_eq!(fixture.read("bad.cmps"), "fn broken( {");
    assert_eq!(
        fixture.read("directive.cmps"),
        "// fmt: on\nfn main(){let x=1;}"
    );
    assert_eq!(
        fixture.read("good.cmps"),
        "fn main() {\n    let x = 1;\n}\n"
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    for error in ["syntax errors", "unopened region", "does not exist"] {
        assert!(stderr.contains(error), "{stderr}");
    }
}

#[test]
fn configuration_precedence_and_stdin_do_not_touch_disk() {
    let fixture = Fixture::new();
    fixture.write("compose.toml", "[format]\nmax_width = 30\n");
    let input = "fn main(){emit(first_value,second_value,suffix:\"done\");}";
    let output = fixture.stdin(&["--stdin", "--stdin-filepath", "unsaved/new.cmps"], input);
    success(&output);
    assert!(String::from_utf8_lossy(&output.stdout).contains("emit(\n"));
    assert!(!fixture.0.join("unsaved/new.cmps").exists());
    let output = fixture.stdin(&["--stdin", "--max-width", "100"], input);
    success(&output);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "fn main() {\n    emit(first_value, second_value, suffix: \"done\");\n}\n"
    );
    assert!(
        !fixture
            .stdin(&["--stdin", "--check"], input)
            .status
            .success()
    );
    let output = fixture.stdin(&["--stdin"], "fn broken( {");
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    assert!(
        !fixture
            .run(&["--stdin-filepath", "a.cmps"])
            .status
            .success()
    );
    assert!(!fixture.run(&["--max-width", "0"]).status.success());
}

#[test]
fn standalone_inputs_work_but_bare_command_requires_a_package() {
    let fixture = Fixture::new();
    fixture.write("sub/a.cmps", "fn main(){let a=1;}");
    assert!(!fixture.run(&[]).status.success());
    success(&fixture.run(&["sub", "sub/a.cmps"]));
    assert_eq!(
        fixture.read("sub/a.cmps"),
        "fn main() {\n    let a = 1;\n}\n"
    );
    fixture.write("compose.toml", "[format]\nmax_width = \"bad\"");
    let output = fixture.run(&["sub/a.cmps"]);
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("positive integer"));
}

#[cfg(unix)]
#[test]
fn directory_symlinks_are_not_followed() {
    let fixture = Fixture::new();
    let outside = Fixture::new();
    fixture.write("compose.toml", "");
    outside.write("a.cmps", "fn main(){let x=1;}");
    std::os::unix::fs::symlink(&outside.0, fixture.0.join("linked")).expect("symlink");
    success(&fixture.run(&[]));
    assert_eq!(outside.read("a.cmps"), "fn main(){let x=1;}");
}

#[cfg(windows)]
#[test]
fn directory_junctions_are_not_followed() {
    let fixture = Fixture::new();
    let outside = Fixture::new();
    fixture.write("compose.toml", "");
    outside.write("a.cmps", "fn main(){let x=1;}");
    let link = fixture.0.join("linked");
    let output = Command::new("cmd")
        .args(["/c", "mklink", "/J"])
        .arg(&link)
        .arg(&outside.0)
        .output()
        .expect("create junction");
    success(&output);
    success(&fixture.run(&[]));
    assert_eq!(outside.read("a.cmps"), "fn main(){let x=1;}");
    // Remove only the link before the fixture removes its own directory.
    std::fs::remove_dir(link).expect("remove junction");
}
