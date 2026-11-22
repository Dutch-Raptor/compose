#![allow(
    clippy::cast_possible_truncation,
    clippy::panic,
    clippy::unwrap_used,
    reason = "short fixture offsets and closed wire messages fail immediately when setup is invalid"
)]

use lsp_server::{Connection, Message, Notification, Request, Response};
use serde_json::{Value, json};
use std::time::Duration;

const URI: &str = "file:///test.cmps";

struct Client {
    connection: Connection,
    thread: std::thread::JoinHandle<()>,
    next_id: i32,
}

impl Client {
    fn new() -> Self {
        Self::with_workspace(&Value::Null)
    }

    fn with_workspace(workspace_folders: &Value) -> Self {
        Self::with_capabilities(workspace_folders, true)
    }

    fn with_capabilities(workspace_folders: &Value, versioned_edits: bool) -> Self {
        Self::with_rename_capabilities(workspace_folders, versioned_edits, true)
    }

    fn with_rename_capabilities(
        workspace_folders: &Value,
        versioned_edits: bool,
        resource_renames: bool,
    ) -> Self {
        let (server, client) = Connection::memory();
        let thread = std::thread::spawn(move || compose_lsp::run(&server).expect("server session"));
        let mut client = Self {
            connection: client,
            thread,
            next_id: 0,
        };
        let initialized = client.request(
            "initialize",
            json!({"workspaceFolders": workspace_folders, "capabilities": {
                "workspace": {"workspaceEdit": {"documentChanges": versioned_edits, "resourceOperations": if resource_renames { json!(["rename"]) } else { json!([]) }}},
                "textDocument": {"publishDiagnostics": {"relatedInformation": true}}
            }}),
        );
        assert_eq!(initialized["capabilities"]["positionEncoding"], "utf-16");
        assert_eq!(
            initialized["capabilities"]["documentFormattingProvider"],
            true
        );
        assert_eq!(initialized["capabilities"]["textDocumentSync"]["change"], 2);
        assert_eq!(
            initialized["capabilities"]["renameProvider"]["prepareProvider"],
            true
        );
        client.notify("initialized", json!({}));
        client
    }

    fn receive(&self) -> Message {
        self.connection
            .receiver
            .recv_timeout(Duration::from_secs(10))
            .expect("timely LSP response")
    }

    fn response(&mut self, method: &str, params: Value) -> Response {
        self.next_id += 1;
        self.connection
            .sender
            .send(Message::Request(Request::new(
                self.next_id.into(),
                method.into(),
                params,
            )))
            .expect("send request");
        let Message::Response(response) = self.receive() else {
            panic!("expected response");
        };
        assert_eq!(response.id, self.next_id.into());
        response
    }

    fn request(&mut self, method: &str, params: Value) -> Value {
        let response = self.response(method, params);
        assert!(response.error.is_none(), "{:?}", response.error);
        response.result.expect("result")
    }

    fn notify(&self, method: &str, params: Value) {
        self.connection
            .sender
            .send(Message::Notification(Notification::new(
                method.into(),
                params,
            )))
            .expect("send notification");
    }

    fn diagnostics(&self) -> Value {
        let Message::Notification(notification) = self.receive() else {
            panic!("expected diagnostics");
        };
        assert_eq!(notification.method, "textDocument/publishDiagnostics");
        notification.params
    }

    fn open(&self, uri: &str, text: &str) -> Value {
        self.notify(
            "textDocument/didOpen",
            json!({"textDocument": {
                "uri": uri, "version": 1, "languageId": "compose", "text": text
            }}),
        );
        self.diagnostics()
    }

    fn close(self) {
        let mut client = self;
        assert!(client.request("shutdown", Value::Null).is_null());
        assert_eq!(
            client
                .response("textDocument/definition", json!({}))
                .error
                .expect("shutdown rejection")
                .code,
            -32600
        );
        client.notify("exit", Value::Null);
        client.thread.join().expect("server joined");
    }
}

fn at(uri: &str, line: u32, character: u32) -> Value {
    json!({"textDocument": {"uri": uri}, "position": {"line": line, "character": character}})
}

fn formatting(uri: &str) -> Value {
    // The standard Compose style intentionally overrides editor indentation.
    json!({"textDocument": {"uri": uri}, "options": {"tabSize": 8, "insertSpaces": false}})
}

#[test]
fn formatting_uses_unsaved_unicode_crlf_buffers_and_is_a_noop_after_application() {
    let project = RenameProject::new();
    project.write("main.cmps", "fn main() {}\n");
    let uri = project.uri("main.cmps");
    let mut client = Client::new();
    let source = "fn main(){\r\nlet café=\"😀\";absent();}";
    let diagnostics = client.open(&uri, source);
    assert!(
        !diagnostics["diagnostics"]
            .as_array()
            .expect("diagnostics")
            .is_empty()
    );
    let edits = client.request("textDocument/formatting", formatting(&uri));
    assert_eq!(edits.as_array().expect("edits").len(), 1);
    assert_eq!(
        edits[0]["range"]["start"],
        json!({"line": 0, "character": 0})
    );
    assert_eq!(
        edits[0]["range"]["end"],
        json!({"line": 1, "character": source.split('\n').nth(1).expect("last line").encode_utf16().count()})
    );
    let output = edits[0]["newText"].as_str().expect("formatted text");
    assert_eq!(
        output,
        "fn main() {\r\n    let café = \"😀\";\r\n    absent();\r\n}\r\n"
    );
    assert_eq!(
        std::fs::read_to_string(project.0.join("main.cmps")).expect("disk"),
        "fn main() {}\n"
    );
    client.notify(
        "textDocument/didChange",
        json!({"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": output}]}),
    );
    client.diagnostics();
    assert_eq!(
        client.request("textDocument/formatting", formatting(&uri)),
        json!([])
    );
    client.close();
}

#[test]
fn formatting_reads_package_width_and_matches_shared_engine() {
    let project = RenameProject::new();
    project.write("compose.toml", "[format]\nmax_width = 30\n");
    let uri = project.uri("main.cmps");
    let mut client = Client::new();
    let source = "fn main(){emit(first_value,second_value,suffix:\"done\");}";
    client.open(&uri, source);
    let edits = client.request("textDocument/formatting", formatting(&uri));
    assert_eq!(
        edits[0]["newText"],
        compose_format::format(source, compose_format::Options { max_width: 30 })
            .expect("shared formatter")
    );
    assert!(
        edits[0]["newText"]
            .as_str()
            .expect("output")
            .contains("emit(\n")
    );
    project.write("compose.toml", "[format]\nmax_width = 100\n");
    let edits = client.request("textDocument/formatting", formatting(&uri));
    assert_eq!(
        edits[0]["newText"],
        compose_format::format(source, compose_format::Options::default()).expect("default width")
    );
    project.write("compose.toml", "[format]\nmax_width = 0\n");
    assert_eq!(
        client
            .response("textDocument/formatting", formatting(&uri))
            .error
            .expect("configuration error")
            .code,
        -32803
    );
    client.close();
}

#[test]
fn formatting_rejects_bad_syntax_and_directives_but_supports_virtual_documents() {
    let mut client = Client::new();
    for (uri, source) in [
        ("untitled:broken", "fn broken( {"),
        ("untitled:directive", "// fmt: on\nlet x=1;"),
    ] {
        client.open(uri, source);
        let response = client.response("textDocument/formatting", formatting(uri));
        assert_eq!(response.error.expect("formatting rejection").code, -32803);
        assert!(response.result.is_none());
    }
    client.open("untitled:valid", "fn main(){let x=1;}");
    assert_eq!(
        client.request("textDocument/formatting", formatting("untitled:valid"))[0]["newText"],
        "fn main() {\n    let x = 1;\n}\n"
    );
    assert_eq!(
        client
            .response("textDocument/formatting", json!({}))
            .error
            .expect("invalid parameters")
            .code,
        -32602
    );
    client.close();
}

struct RenameProject(std::path::PathBuf);

impl RenameProject {
    fn new() -> Self {
        let directory = std::env::temp_dir().join(format!(
            "compose-lsp-resources-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .expect("clock")
                .as_nanos()
        ));
        std::fs::create_dir(&directory).expect("temporary project");
        let project = Self(directory.canonicalize().expect("project path"));
        project.write("compose.toml", "");
        project
    }

    fn write(&self, relative: &str, text: &str) {
        let path = self.0.join(relative);
        std::fs::create_dir_all(path.parent().expect("parent")).expect("parents");
        std::fs::write(path, text).expect("source");
    }

    fn uri(&self, relative: &str) -> String {
        let path = self.0.join(relative).to_string_lossy().replace('\\', "/");
        let path = path.strip_prefix("//?/").unwrap_or(&path);
        let path: String = path
            .bytes()
            .map(|byte| {
                if byte.is_ascii_alphanumeric() || b"/:._-~".contains(&byte) {
                    char::from(byte).to_string()
                } else {
                    format!("%{byte:02X}")
                }
            })
            .collect();
        format!(
            "{}{path}",
            if cfg!(windows) { "file:///" } else { "file://" }
        )
    }

    fn path(&self, uri: &Value) -> std::path::PathBuf {
        let prefix = self.uri("");
        let suffix = uri
            .as_str()
            .expect("URI")
            .strip_prefix(&prefix)
            .expect("operation stays in test project")
            .trim_start_matches('/');
        // Test resource basenames are ASCII; the project prefix may be escaped.
        self.0.join(suffix)
    }

    fn apply(&self, edit: &Value) {
        fn offset(text: &str, position: &Value) -> usize {
            let line =
                usize::try_from(position["line"].as_u64().expect("line")).expect("line index");
            let character = usize::try_from(position["character"].as_u64().expect("column"))
                .expect("column index");
            let line_start: usize = text.split_inclusive('\n').take(line).map(str::len).sum();
            let mut units = 0;
            for (byte, ch) in text[line_start..].char_indices() {
                if units == character {
                    return line_start + byte;
                }
                units += ch.len_utf16();
            }
            assert_eq!(units, character);
            text.len()
        }
        for operation in edit["documentChanges"].as_array().expect("operations") {
            if operation["kind"] == "rename" {
                assert_eq!(operation["options"]["overwrite"], false);
                std::fs::rename(
                    self.path(&operation["oldUri"]),
                    self.path(&operation["newUri"]),
                )
                .expect("resource rename");
            } else {
                let path = self.path(&operation["textDocument"]["uri"]);
                let text = std::fs::read_to_string(&path).expect("source before edit");
                let mut result = text.clone();
                for edit in operation["edits"]
                    .as_array()
                    .expect("text edits")
                    .iter()
                    .rev()
                {
                    result.replace_range(
                        offset(&text, &edit["range"]["start"])
                            ..offset(&text, &edit["range"]["end"]),
                        edit["newText"].as_str().expect("replacement"),
                    );
                }
                std::fs::write(path, result).expect("apply text edits");
            }
        }
    }
}

impl Drop for RenameProject {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).expect("remove temporary project");
    }
}

#[test]
fn module_rename_moves_resources_and_preserves_the_root_graph() {
    for layout in ["flat", "directory", "inline", "inline_external"] {
        let project = RenameProject::new();
        let declaration = if layout.starts_with("inline") {
            if layout == "inline_external" {
                "mod child { pub mod nested; pub fn read() -> Int { nested::value() } }"
            } else {
                "mod child { pub fn read() -> Int { 1 } }"
            }
        } else {
            "mod child;"
        };
        let root = format!(
            "{declaration} use child as alias; fn main() {{ child::read(); alias::read(); }}"
        );
        project.write("main.cmps", &root);
        project.write(
            "unreachable.cmps",
            "mod child; fn main() { child::read(); }",
        );
        if !layout.starts_with("inline") {
            project.write(
                if layout == "flat" {
                    "child.cmps"
                } else {
                    "child/mod.cmps"
                },
                "pub mod nested; pub fn read() -> Int { crate::child::nested::value() }",
            );
        }
        if layout != "inline" {
            project.write("child/nested.cmps", "pub fn value() -> Int { 1 }");
        }
        let root_uri = project.uri("main.cmps");
        let mut client = Client::new();
        assert_eq!(client.open(&root_uri, &root)["diagnostics"], json!([]));
        let prepared = client.request("textDocument/prepareRename", at(&root_uri, 0, 5));
        assert_eq!(prepared["placeholder"], "child");
        let mut params = at(&root_uri, 0, 5);
        params["newName"] = json!("renamed");
        let edit = client.request("textDocument/rename", params);
        let operations = edit["documentChanges"].as_array().expect("changes");
        let moves: Vec<_> = operations
            .iter()
            .filter(|op| op["kind"] == "rename")
            .collect();
        assert_eq!(
            moves.len(),
            match layout {
                "flat" => 2,
                "inline" => 0,
                _ => 1,
            }
        );
        assert!(
            operations
                .iter()
                .take_while(|op| op["kind"].is_null())
                .all(|op| op["textDocument"]["uri"] != project.uri("unreachable.cmps"))
        );
        if layout == "flat" {
            assert_eq!(moves[0]["newUri"], project.uri("renamed.cmps"));
        }
        if layout != "inline" {
            assert_eq!(
                moves.last().expect("directory move")["newUri"],
                project.uri("renamed")
            );
        }
        client.close();
        project.apply(&edit);
        let renamed_root =
            std::fs::read_to_string(project.0.join("main.cmps")).expect("renamed entry");
        assert!(
            renamed_root.contains("use renamed as alias")
                && renamed_root.contains("renamed::read(); alias::read()")
        );
        assert_eq!(
            std::fs::read_to_string(project.0.join("unreachable.cmps"))
                .expect("unreachable source"),
            "mod child; fn main() { child::read(); }"
        );
        let check = Client::new();
        assert_eq!(
            check.open(&root_uri, &renamed_root)["diagnostics"],
            json!([]),
            "{layout}"
        );
        check.close();
    }
}

#[test]
fn module_resource_rename_rejects_collisions_and_missing_client_support() {
    let project = RenameProject::new();
    let root = "mod child; fn main() { child::value(); }";
    project.write("main.cmps", root);
    project.write("child.cmps", "pub fn value() -> Int { 1 }");
    project.write("occupied/mod.cmps", "");
    let root_uri = project.uri("main.cmps");
    let mut client = Client::new();
    client.open(&root_uri, root);
    let mut params = at(&root_uri, 0, 5);
    params["newName"] = json!("occupied");
    let error = client
        .response("textDocument/rename", params)
        .error
        .expect("collision");
    assert!(error.message.contains("already exists"));
    client.close();
    for (versioned, resources) in [(false, true), (true, false)] {
        let mut client = Client::with_rename_capabilities(&Value::Null, versioned, resources);
        client.open(&root_uri, root);
        let mut params = at(&root_uri, 0, 5);
        params["newName"] = json!("renamed");
        assert!(
            client
                .response("textDocument/rename", params)
                .error
                .expect("client support")
                .message
                .contains("documentChanges")
        );
        client.close();
    }
}

#[cfg(windows)]
#[test]
fn module_resources_can_be_renamed_with_only_a_case_change() {
    let project = RenameProject::new();
    let root = "mod child; fn main() { child::value(); }";
    project.write("main.cmps", root);
    project.write("child/mod.cmps", "pub fn value() -> Int { 1 }");
    let root_uri = project.uri("main.cmps");
    let mut client = Client::new();
    client.open(&root_uri, root);
    let mut params = at(&root_uri, 0, 5);
    params["newName"] = json!("Child");
    let edit = client.request("textDocument/rename", params);
    assert_eq!(edit["documentChanges"][1]["newUri"], project.uri("Child"));
    client.close();
    project.apply(&edit);
    let root = std::fs::read_to_string(project.0.join("main.cmps")).expect("updated root");
    let client = Client::new();
    assert_eq!(client.open(&root_uri, &root)["diagnostics"], json!([]));
    client.close();
}

#[test]
fn member_renames_span_only_modules_reachable_from_the_root() {
    for (needle, new_name) in [
        ("value: Int", "count"),
        ("read(self)", "inspect"),
        ("name(self)", "label"),
    ] {
        let project = RenameProject::new();
        let root = "mod child; pub interface Named { fn name(self) -> String; } fn main() { let label = child::Label{value: 1}; label.value; label.read(); label.name(); let erased: Named = label; erased.name(); }";
        let child = "use super::Named; pub class Label { pub value: Int } impl Label { pub fn read(self) -> Int { self.value } } impl Named for Label { fn name(self) -> String { \"a\" } }";
        project.write("main.cmps", root);
        project.write("child.cmps", child);
        project.write("unreachable.cmps", child);
        let root_uri = project.uri("main.cmps");
        let child_uri = project.uri("child.cmps");
        let mut client = Client::new();
        assert_eq!(client.open(&root_uri, root)["diagnostics"], json!([]));
        assert_eq!(client.open(&child_uri, child)["diagnostics"], json!([]));
        client.diagnostics();
        let mut params = at(
            &child_uri,
            0,
            u32::try_from(child.find(needle).expect("member token")).expect("column"),
        );
        assert_eq!(
            client.request("textDocument/prepareRename", params.clone())["placeholder"],
            needle.split([':', '(']).next().expect("name")
        );
        params["newName"] = json!(new_name);
        let edit = client.request("textDocument/rename", params);
        let changes = edit["documentChanges"].as_array().expect("changes");
        assert_eq!(changes.len(), 2);
        assert!(
            changes
                .iter()
                .all(|change| change["textDocument"]["version"] == 1)
        );
        assert!(
            changes
                .iter()
                .all(|change| change["textDocument"]["uri"] == root_uri
                    || change["textDocument"]["uri"] == child_uri)
        );
        client.close();
        project.apply(&edit);
        assert_eq!(
            std::fs::read_to_string(project.0.join("unreachable.cmps")).expect("unreachable"),
            child
        );
        let updated = std::fs::read_to_string(project.0.join("main.cmps")).expect("updated entry");
        assert!(updated.contains(new_name));
        let check = Client::new();
        assert_eq!(
            check.open(&root_uri, &updated)["diagnostics"],
            json!([]),
            "{needle}"
        );
        check.close();
    }
}

#[test]
fn resource_rename_notifications_preserve_unsaved_module_buffers() {
    for layout in ["flat", "directory"] {
        let project = RenameProject::new();
        let root = "mod child; fn main() { child::value(); }";
        let relative = if layout == "flat" {
            "child.cmps"
        } else {
            "child/mod.cmps"
        };
        let renamed_relative = if layout == "flat" {
            "renamed.cmps"
        } else {
            "renamed/mod.cmps"
        };
        project.write("main.cmps", root);
        project.write(relative, "pub fn value() -> Int { 1 }");
        let root_uri = project.uri("main.cmps");
        let child_uri = project.uri(relative);
        let new_uri = project.uri(renamed_relative);
        let unsaved = "// unsaved\npub fn value() -> Int { 2 }";
        let mut client = Client::new();
        client.open(&root_uri, root);
        client.open(&child_uri, unsaved);
        client.diagnostics();
        let mut params = at(&root_uri, 0, 5);
        params["newName"] = json!("renamed");
        let edit = client.request("textDocument/rename", params);
        project.apply(&edit);
        let updated_root =
            std::fs::read_to_string(project.0.join("main.cmps")).expect("updated root");
        client.notify("textDocument/didChange", json!({"textDocument": {"uri": root_uri, "version": 2}, "contentChanges": [{"text": updated_root}]}));
        client.diagnostics();
        client.diagnostics();
        let moves: Vec<_> = edit["documentChanges"]
            .as_array()
            .expect("operations")
            .iter()
            .filter(|op| op["kind"] == "rename")
            .map(|op| json!({"oldUri": op["oldUri"], "newUri": op["newUri"]}))
            .collect();
        client.notify("workspace/didRenameFiles", json!({"files": moves}));
        let cleared = client.diagnostics();
        assert_eq!(cleared["uri"], child_uri);
        assert_eq!(cleared["diagnostics"], json!([]));
        for _ in 0..2 {
            assert_eq!(client.diagnostics()["diagnostics"], json!([]));
        }
        let mut params = at(&new_uri, 1, 8);
        params["newName"] = json!("count");
        let next_edit = client.request("textDocument/rename", params);
        let child = next_edit["documentChanges"]
            .as_array()
            .expect("edits")
            .iter()
            .find(|change| change["textDocument"]["uri"] == new_uri)
            .expect("moved buffer");
        assert_eq!(child["textDocument"]["version"], 1);
        assert_eq!(child["edits"][0]["range"]["start"]["line"], 1);
        assert!(
            client
                .request("textDocument/prepareRename", at(&child_uri, 1, 8))
                .is_null()
        );
        client.close();
    }
}

#[test]
fn rename_uses_utf16_ranges_and_current_versions_with_both_edit_formats() {
    for versioned in [false, true] {
        let mut client = Client::with_capabilities(&Value::Null, versioned);
        let text = "fn main() {\r\n// 😀\r\nlet café = 1; { let café = 2; café; }; café;\r\n}";
        client.open(URI, "fn main() { let old = 1; }");
        client.notify(
            "textDocument/didChange",
            json!({
                "textDocument": {"uri": URI, "version": 7},
                "contentChanges": [{"text": text}]
            }),
        );
        client.diagnostics();
        let position = at(URI, 2, 5);
        let prepared = client.request("textDocument/prepareRename", position.clone());
        assert_eq!(
            prepared,
            json!({"range": {
            "start": {"line": 2, "character": 4}, "end": {"line": 2, "character": 8}
        }, "placeholder": "café"})
        );
        let mut params = position.clone();
        params["newName"] = json!("renamed");
        let edit = client.request("textDocument/rename", params.clone());
        let edits = if versioned {
            assert_eq!(
                edit["documentChanges"][0]["textDocument"],
                json!({"uri": URI, "version": 7})
            );
            &edit["documentChanges"][0]["edits"]
        } else {
            &edit["changes"][URI]
        };
        let edits = edits.as_array().expect("rename test setup or result");
        assert_eq!(edits.len(), 2);
        assert!(edits.iter().all(|edit| edit["newText"] == "renamed"));
        assert_eq!(edits[0]["range"], prepared["range"]);
        assert_eq!(edits[1]["range"]["start"]["character"], 39);
        for name in ["fn", "_", "two words", ""] {
            params["newName"] = json!(name);
            assert_eq!(
                client
                    .response("textDocument/rename", params.clone())
                    .error
                    .expect("rename test setup or result")
                    .code,
                -32602
            );
        }
        assert!(
            client
                .request("textDocument/prepareRename", at(URI, 1, 3))
                .is_null()
        );
        let mut absent = at("untitled:absent", 0, 0);
        absent["newName"] = json!("renamed");
        assert!(client.request("textDocument/rename", absent).is_null());
        client.close();
    }
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "one end-to-end scenario keeps linked rename state and assertions visible together"
)]
fn rename_linked_symbols_preserves_explicit_aliases_and_edits_closed_modules() {
    let directory = std::env::temp_dir().join(format!(
        "compose-lsp-rename-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .expect("rename test setup or result")
            .as_nanos()
    ));
    std::fs::create_dir(&directory).expect("rename test setup or result");
    let directory = directory
        .canonicalize()
        .expect("rename test setup or result");
    let root_text =
        "mod child; use child::{value, value as alias}; fn main() { value(); alias(); }";
    let child_text = "pub fn value() -> Int { 1 }";
    std::fs::write(directory.join("compose.toml"), "").expect("rename test setup or result");
    std::fs::write(directory.join("main.cmps"), root_text).expect("rename test setup or result");
    std::fs::write(directory.join("child.cmps"), child_text).expect("rename test setup or result");
    let path = directory
        .to_str()
        .expect("rename test setup or result")
        .replace('\\', "/");
    let path = path
        .strip_prefix("//?/")
        .unwrap_or(&path)
        .replace(' ', "%20");
    let prefix = if cfg!(windows) { "file:///" } else { "file://" };
    let root_uri = format!("{prefix}{path}/main.cmps");
    let child_uri = format!("{prefix}{path}/child.cmps");
    let mut client = Client::new();
    assert_eq!(client.open(&root_uri, root_text)["diagnostics"], json!([]));
    let mut params = at(
        &root_uri,
        0,
        root_text
            .rfind("value()")
            .expect("rename test setup or result") as u32,
    );
    params["newName"] = json!("renamed");
    let original = client.request("textDocument/rename", params);
    let changes = original["documentChanges"]
        .as_array()
        .expect("rename test setup or result");
    assert_eq!(changes.len(), 2);
    let root = changes
        .iter()
        .find(|edit| edit["textDocument"]["uri"] == root_uri)
        .expect("rename test setup or result");
    let child = changes
        .iter()
        .find(|edit| edit["textDocument"]["uri"] == child_uri)
        .expect("rename test setup or result");
    assert_eq!(root["textDocument"]["version"], 1);
    assert!(child["textDocument"]["version"].is_null());
    assert_eq!(
        root["edits"]
            .as_array()
            .expect("rename test setup or result")
            .len(),
        3
    );
    assert_eq!(
        child["edits"]
            .as_array()
            .expect("rename test setup or result")
            .len(),
        1
    );
    let mut params = at(
        &root_uri,
        0,
        root_text
            .rfind("alias()")
            .expect("rename test setup or result") as u32,
    );
    params["newName"] = json!("other_alias");
    let alias = client.request("textDocument/rename", params);
    assert_eq!(
        alias["documentChanges"]
            .as_array()
            .expect("rename test setup or result")
            .len(),
        1
    );
    assert_eq!(
        alias["documentChanges"][0]["edits"]
            .as_array()
            .expect("rename test setup or result")
            .len(),
        2
    );
    // Renaming from an unsaved imported buffer must also include the entry file.
    let unsaved = "// unsaved\n\npub fn value() -> Int { 2 }";
    assert_eq!(client.open(&child_uri, unsaved)["diagnostics"], json!([]));
    client.diagnostics();
    let mut params = at(&child_uri, 2, 8);
    params["newName"] = json!("renamed");
    let from_child = client.request("textDocument/rename", params);
    let changes = from_child["documentChanges"]
        .as_array()
        .expect("rename test setup or result");
    let child = changes
        .iter()
        .find(|edit| edit["textDocument"]["uri"] == child_uri)
        .expect("rename test setup or result");
    assert_eq!(changes.len(), 2);
    assert_eq!(child["textDocument"]["version"], 1);
    assert_eq!(
        child["edits"][0]["range"]["start"],
        json!({"line": 2, "character": 7})
    );
    assert!(
        client
            .request("textDocument/prepareRename", at(&root_uri, 0, 4))
            .is_object()
    );
    client.close();
    std::fs::remove_dir_all(directory).expect("rename test setup or result");
}

#[test]
fn checked_in_modules_example_is_valid_in_the_lsp() {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../examples/modules/main.cmps")
        .canonicalize()
        .unwrap();
    let path_text = path.to_str().unwrap().replace('\\', "/");
    let path_text = path_text
        .strip_prefix("//?/")
        .unwrap_or(&path_text)
        .replace(' ', "%20");
    let uri = if cfg!(windows) {
        format!("file:///{path_text}")
    } else {
        format!("file://{path_text}")
    };
    let mut client = Client::new();
    let text = std::fs::read_to_string(path).unwrap();
    // Find tokens so harmless edits to the runnable example do not move test cursors.
    let token = |needle: &str, offset: usize| {
        let prefix = &text[..text.find(needle).unwrap() + offset];
        let line = prefix.bytes().filter(|byte| *byte == b'\n').count() as u32;
        let character = prefix.rsplit('\n').next().unwrap().encode_utf16().count() as u32;
        at(&uri, line, character)
    };
    let diagnostics = client.open(&uri, &text);
    assert_eq!(diagnostics["diagnostics"], json!([]), "{diagnostics}");
    let alias = client.request("textDocument/definition", token("Count {", 0));
    assert_eq!(alias["uri"], uri);
    assert_eq!(alias["range"]["start"], token("as Count", 3)["position"]);
    let original = client.request("textDocument/definition", token("counting::Counter", 10));
    assert_eq!(original["uri"], uri.replace("main.cmps", "counting.cmps"));
    for (needle, offset, suffix) in [
        ("mod counting", 4, "counting.cmps"),
        ("mod messaging", 4, "messaging/mod.cmps"),
        ("use counting", 4, "counting.cmps"),
        ("counting::detail", 0, "counting.cmps"),
    ] {
        let module = client.request("textDocument/definition", token(needle, offset));
        assert_eq!(module["uri"], uri.replace("main.cmps", suffix));
        assert_eq!(module["range"]["start"], json!({"line": 0, "character": 0}));
        assert_eq!(module["range"]["end"], json!({"line": 0, "character": 0}));
    }
    client.close();
}

#[test]
fn package_modules_use_linked_analysis_and_unsaved_imports() {
    let directory = std::env::temp_dir().join(format!(
        "compose-lsp-linked-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&directory).unwrap();
    let directory = directory.canonicalize().unwrap();
    std::fs::write(directory.join("compose.toml"), "").unwrap();
    let root_text = "mod child; use child::value; fn main() { let count: Int = value(); }";
    let child_text = "pub fn value() -> Int { 1 }";
    std::fs::write(directory.join("main.cmps"), root_text).unwrap();
    std::fs::write(directory.join("child.cmps"), child_text).unwrap();
    let uri = |path: &std::path::Path| {
        let path = path.to_str().unwrap().replace('\\', "/");
        let path = path
            .strip_prefix("//?/")
            .unwrap_or(&path)
            .replace(' ', "%20");
        if cfg!(windows) {
            format!("file:///{path}")
        } else {
            format!("file://{path}")
        }
    };
    let root_uri = uri(&directory.join("main.cmps"));
    let child_uri = uri(&directory.join("child.cmps"));
    let mut client =
        Client::with_workspace(&json!([{ "uri": uri(&directory), "name": "modules" }]));
    assert_eq!(client.open(&root_uri, root_text)["diagnostics"], json!([]));
    let offset = root_text.rfind("value()").unwrap() as u32;
    let definition = client.request("textDocument/definition", at(&root_uri, 0, offset));
    assert_eq!(definition["uri"], child_uri);
    assert_eq!(
        client.open(&child_uri, child_text)["diagnostics"],
        json!([])
    );
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    client.notify(
        "textDocument/didChange",
        json!({
            "textDocument": { "uri": child_uri, "version": 2 },
            "contentChanges": [{"text": "pub fn value() -> Bool { true }"}]
        }),
    );
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    let diagnostics = client.diagnostics();
    assert_eq!(diagnostics["uri"], root_uri);
    assert!(
        diagnostics["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|diagnostic| diagnostic["message"]
                .as_str()
                .unwrap()
                .contains("expected Int, found Bool")),
        "{diagnostics}"
    );
    client.notify(
        "textDocument/didClose",
        json!({"textDocument": {"uri": child_uri}}),
    );
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    client.close();
    std::fs::remove_dir_all(directory).unwrap();
}

#[test]
fn omitted_return_type_defaults_to_unit() {
    let client = Client::new();
    let diagnostics = client.open(URI, "fn main() {}\nfn test() { let result: () = main(); }");
    assert_eq!(diagnostics["diagnostics"], json!([]));
    client.close();
}

#[test]
fn live_diagnostics_quick_fix_and_close() {
    let mut client = Client::new();
    let diagnostics = client.open(URI, "fn main() {\nlet value = 1 let other = 2;\n}");
    let errors = diagnostics["diagnostics"].as_array().expect("diagnostics");
    let missing_semicolon = errors
        .iter()
        .find(|d| d["code"] == "E0006")
        .expect("semicolon error");
    assert_eq!(missing_semicolon["severity"], 1);
    let actions = client.request(
        "textDocument/codeAction",
        json!({
            "textDocument": {"uri": URI}, "range": missing_semicolon["range"],
            "context": {"diagnostics": errors, "only": ["quickfix"]}
        }),
    );
    let action = &actions[0];
    assert_eq!(action["kind"], "quickfix");
    let edit = &action["edit"]["documentChanges"][0];
    assert_eq!(edit["textDocument"]["version"], 1);
    assert_eq!(edit["edits"][0]["newText"], "let value = 1;");
    client.notify("textDocument/didChange", json!({
        "textDocument": {"uri": URI, "version": 2},
        "contentChanges": [{"range": edit["edits"][0]["range"], "text": edit["edits"][0]["newText"]}]
    }));
    let clean = client.diagnostics();
    assert_eq!(clean["version"], 2);
    assert_eq!(clean["diagnostics"], json!([]));
    client.notify(
        "textDocument/didClose",
        json!({"textDocument": {"uri": URI}}),
    );
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    assert!(
        client
            .request("textDocument/definition", at(URI, 1, 5))
            .is_null()
    );
    client.close();
}

#[test]
fn navigation_respects_shadowing_and_document_boundaries() {
    let mut client = Client::new();
    client.open(
        URI,
        "fn main() {\nlet value = 1;\n{ let value = 2; value; };\nvalue;\n}",
    );
    client.open(
        "untitled:other.cmps",
        "fn main() { let value = true; value; }",
    );
    let outer = client.request("textDocument/definition", at(URI, 3, 2));
    assert_eq!(outer["range"]["start"], json!({"line": 1, "character": 4}));
    let inner = client.request("textDocument/definition", at(URI, 2, 18));
    assert_eq!(inner["range"]["start"], json!({"line": 2, "character": 6}));
    let mut params = at(URI, 1, 5);
    params["context"] = json!({"includeDeclaration": false});
    let references = client.request("textDocument/references", params.clone());
    assert_eq!(references.as_array().expect("references").len(), 1);
    assert_eq!(references[0]["uri"], URI);
    assert_eq!(references[0]["range"]["start"]["line"], 3);
    params["context"]["includeDeclaration"] = json!(true);
    assert_eq!(
        client
            .request("textDocument/references", params)
            .as_array()
            .expect("references")
            .len(),
        2
    );
    client.close();
}

#[test]
fn functions_parameters_and_unresolved_names() {
    let mut client = Client::new();
    client.open(
        URI,
        "fn identity<T>(value: T) -> T { value } fn main() {\nidentity(1);\nmissing; }",
    );
    assert_eq!(
        client.request("textDocument/definition", at(URI, 1, 2))["range"]["start"],
        json!({"line": 0, "character": 3})
    );
    assert_eq!(
        client.request("textDocument/definition", at(URI, 0, 33))["range"]["start"],
        json!({"line": 0, "character": 15})
    );
    assert_eq!(
        client.request("textDocument/definition", at(URI, 0, 22))["range"]["start"],
        json!({"line": 0, "character": 12})
    );
    assert!(
        client
            .request("textDocument/definition", at(URI, 2, 2))
            .is_null()
    );
    assert_eq!(
        client
            .response("unknown/request", json!({}))
            .error
            .expect("unknown request")
            .code,
        -32601
    );
    assert_eq!(
        client
            .response("textDocument/definition", json!({}))
            .error
            .expect("bad params")
            .code,
        -32602
    );
    client.close();
}

#[test]
fn utf16_incremental_edits_and_stale_versions() {
    let mut client = Client::new();
    let diagnostics = client.open(URI, "fn main() {\r\n// 😀\r\nlet value = 1;\r\nvalue;\r\n}");
    assert_eq!(diagnostics["diagnostics"], json!([]));
    client.notify("textDocument/didChange", json!({
        "textDocument": {"uri": URI, "version": 2}, "contentChanges": [
            {"range": {"start": {"line": 1, "character": 3}, "end": {"line": 1, "character": 5}}, "text": "é"},
            {"range": {"start": {"line": 2, "character": 12}, "end": {"line": 2, "character": 13}}, "text": "true"}
        ]
    }));
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    client.notify("textDocument/didChange", json!({"textDocument": {"uri": URI, "version": 1}, "contentChanges": [{"text": "garbage"}]}));
    assert_eq!(
        client.request("textDocument/definition", at(URI, 3, 2))["range"]["start"]["line"],
        2
    );
    client.close();
}

#[test]
fn malformed_source_recovers_on_the_next_edit() {
    let mut client = Client::new();
    client.open(URI, "");
    for (index, text) in [
        "fn",
        "fn broken(",
        "let",
        "let value =",
        "{",
        "fn broken() -> {",
        "fn main() {\nlet value = 1; value;\n}",
    ]
    .iter()
    .enumerate()
    {
        client.notify("textDocument/didChange", json!({
            "textDocument": {"uri": URI, "version": index + 2}, "contentChanges": [{"text": text}]
        }));
        client.diagnostics();
    }
    assert_eq!(
        client.request("textDocument/definition", at(URI, 1, 16))["range"]["start"]["character"],
        4
    );
    client.close();
}

#[test]
fn hover_shows_inferred_types_and_named_generic_signatures() {
    let mut client = Client::new();
    client.open(
        URI,
        "fn identity<T>(value: T) -> T { value } fn main() {\nlet answer = identity(1);\nanswer;\n// comment\n}",
    );
    let hover = client.request("textDocument/hover", at(URI, 1, 5));
    assert_eq!(hover["contents"]["value"], "answer: Int");
    assert_eq!(hover["range"]["start"], json!({"line": 1, "character": 4}));
    assert_eq!(
        client.request("textDocument/hover", at(URI, 2, 2))["contents"]["value"],
        "answer: Int"
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 1, 15))["contents"]["value"],
        "identity<T>: fn(T) -> T"
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 0, 33))["contents"]["value"],
        "value: T"
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 1, 22))["contents"]["value"],
        "Int"
    );
    assert!(
        client
            .request("textDocument/hover", at(URI, 3, 5))
            .is_null()
    );
    client.notify("textDocument/didChange", json!({"textDocument": {"uri": URI, "version": 2}, "contentChanges": [{"text": "fn main() {\nlet answer = true; answer;\n}"}]}));
    client.diagnostics();
    assert_eq!(
        client.request("textDocument/hover", at(URI, 1, 20))["contents"]["value"],
        "answer: Bool"
    );
    client.close();
}

#[test]
fn output_signatures_coercion_hover_and_never_warning() {
    let mut client = Client::new();
    let diagnostics = client.open(
        URI,
        "fn main() {\nprintln(42);\n} fn abort() -> ! { panic(\"stop\"); return; }\n",
    );
    let diagnostics = diagnostics["diagnostics"].as_array().unwrap();
    assert_eq!(diagnostics.iter().filter(|d| d["severity"] == 2).count(), 1);
    let hover = client.request("textDocument/hover", at(URI, 1, 9));
    assert!(hover.to_string().contains("Int"), "{hover}");
    assert!(
        hover.to_string().contains("Coerced to `Display`"),
        "{hover}"
    );
    let hover = client.request("textDocument/hover", at(URI, 1, 2));
    assert!(hover.to_string().contains("...Display"), "{hover}");
    client.close();
}

#[test]
fn hover_shows_source_class_fields_and_methods() {
    let mut client = Client::new();
    client.open(
        URI,
        "class Rect {\n    /// Horizontal size.\n    width: Int,\n}\nimpl Rect {\n    /// Returns the horizontal size.\n    pub fn get_width(self) -> Int { self.width }\n} fn main() {\nlet rect = Rect { width: 3 };\nlet field = rect.width;\nlet method = rect.get_width();\nclass Box<T> { value: T }\nlet boxed: Box<Int> = Box { value: 4 };\nlet item = boxed.value;\n}",
    );

    assert_eq!(
        client.request("textDocument/hover", at(URI, 2, 6))["contents"]["value"],
        "```compose\nwidth: Int\n```\n\nHorizontal size."
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 9, 19))["contents"]["value"],
        "```compose\nwidth: Int\n```\n\nHorizontal size."
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 6, 13))["contents"]["value"],
        "```compose\nget_width: fn(root::Rect) -> Int\n```\n\nReturns the horizontal size."
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 10, 21))["contents"]["value"],
        "```compose\nget_width: fn(root::Rect) -> Int\n```\n\nReturns the horizontal size."
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 11, 16))["contents"]["value"],
        "value: T"
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 13, 19))["contents"]["value"],
        "value: Int"
    );
    client.close();
}

#[test]
fn executable_speaks_framed_stdio_without_stdout_noise() {
    use std::io::BufReader;
    use std::process::{Command, Stdio};
    let mut child = Command::new(env!("CARGO_BIN_EXE_compose-lsp"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .spawn()
        .expect("server process");
    let mut stdin = child.stdin.take().expect("stdin");
    let mut stdout = BufReader::new(child.stdout.take().expect("stdout"));
    let (send, receive) = std::sync::mpsc::channel();
    let reader = std::thread::spawn(move || {
        while let Some(message) = Message::read(&mut stdout).expect("valid framing") {
            send.send(message).expect("reader result");
        }
    });
    Message::Request(Request::new(
        1.into(),
        "initialize".into(),
        json!({"capabilities": {}}),
    ))
    .write(&mut stdin)
    .expect("initialize");
    assert!(matches!(
        receive
            .recv_timeout(Duration::from_secs(10))
            .expect("initialize reply"),
        Message::Response(_)
    ));
    Message::Notification(Notification::new("initialized".into(), json!({})))
        .write(&mut stdin)
        .expect("initialized");
    Message::Notification(Notification::new(
        "textDocument/didOpen".into(),
        json!({"textDocument": {
            "uri": URI, "version": 1, "languageId": "compose", "text": "fn main() { missing; }"
        }}),
    ))
    .write(&mut stdin)
    .expect("open");
    let Message::Notification(diagnostics) = receive
        .recv_timeout(Duration::from_secs(10))
        .expect("diagnostics")
    else {
        panic!("expected diagnostics");
    };
    assert_eq!(diagnostics.method, "textDocument/publishDiagnostics");
    assert!(
        !diagnostics.params["diagnostics"]
            .as_array()
            .expect("errors")
            .is_empty()
    );
    Message::Request(Request::new(2.into(), "shutdown".into(), Value::Null))
        .write(&mut stdin)
        .expect("shutdown");
    receive
        .recv_timeout(Duration::from_secs(10))
        .expect("shutdown reply");
    Message::Notification(Notification::new("exit".into(), Value::Null))
        .write(&mut stdin)
        .expect("exit");
    drop(stdin);
    assert!(child.wait().expect("exit status").success());
    reader.join().expect("reader finished");
}
