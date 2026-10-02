#![allow(clippy::panic)] // Unexpected wire messages should fail these protocol tests.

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
        Self::with_workspace(Value::Null)
    }

    fn with_workspace(workspace_folders: Value) -> Self {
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
                "workspace": {"workspaceEdit": {"documentChanges": true}},
                "textDocument": {"publishDiagnostics": {"relatedInformation": true}}
            }}),
        );
        assert_eq!(initialized["capabilities"]["positionEncoding"], "utf-16");
        assert_eq!(initialized["capabilities"]["textDocumentSync"]["change"], 2);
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
    let original = client.request("textDocument/definition", token("counter::Counter", 9));
    assert_eq!(original["uri"], uri.replace("main.cmps", "counter.cmps"));
    for (needle, offset, suffix) in [
        ("mod counter", 4, "counter.cmps"),
        ("mod messages", 4, "messages/mod.cmps"),
        ("use counter", 4, "counter.cmps"),
        ("counter::detail", 0, "counter.cmps"),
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
    let mut client = Client::with_workspace(json!([{ "uri": uri(&directory), "name": "modules" }]));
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
    let diagnostics = client.open(URI, "fn main() {}\nlet result: () = main();");
    assert_eq!(diagnostics["diagnostics"], json!([]));
    client.close();
}

#[test]
fn live_diagnostics_quick_fix_and_close() {
    let mut client = Client::new();
    let diagnostics = client.open(URI, "let value = 1 let other = 2;");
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
            .request("textDocument/definition", at(URI, 0, 5))
            .is_null()
    );
    client.close();
}

#[test]
fn navigation_respects_shadowing_and_document_boundaries() {
    let mut client = Client::new();
    client.open(URI, "let value = 1;\n{ let value = 2; value; };\nvalue;");
    client.open("untitled:other.cmps", "let value = true; value;");
    let outer = client.request("textDocument/definition", at(URI, 2, 2));
    assert_eq!(outer["range"]["start"], json!({"line": 0, "character": 4}));
    let inner = client.request("textDocument/definition", at(URI, 1, 18));
    assert_eq!(inner["range"]["start"], json!({"line": 1, "character": 6}));
    let mut params = at(URI, 0, 5);
    params["context"] = json!({"includeDeclaration": false});
    let references = client.request("textDocument/references", params.clone());
    assert_eq!(references.as_array().expect("references").len(), 1);
    assert_eq!(references[0]["uri"], URI);
    assert_eq!(references[0]["range"]["start"]["line"], 2);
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
        "fn identity<T>(value: T) -> T { value }\nidentity(1);\nmissing;",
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
    let diagnostics = client.open(URI, "// 😀\r\nlet value = 1;\r\nvalue;\r\n");
    assert_eq!(diagnostics["diagnostics"], json!([]));
    client.notify("textDocument/didChange", json!({
        "textDocument": {"uri": URI, "version": 2}, "contentChanges": [
            {"range": {"start": {"line": 0, "character": 3}, "end": {"line": 0, "character": 5}}, "text": "é"},
            {"range": {"start": {"line": 1, "character": 12}, "end": {"line": 1, "character": 13}}, "text": "true"}
        ]
    }));
    assert_eq!(client.diagnostics()["diagnostics"], json!([]));
    client.notify("textDocument/didChange", json!({"textDocument": {"uri": URI, "version": 1}, "contentChanges": [{"text": "garbage"}]}));
    assert_eq!(
        client.request("textDocument/definition", at(URI, 2, 2))["range"]["start"]["line"],
        1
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
        "let value = 1; value;",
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
        client.request("textDocument/definition", at(URI, 0, 16))["range"]["start"]["character"],
        4
    );
    client.close();
}

#[test]
fn hover_shows_inferred_types_and_named_generic_signatures() {
    let mut client = Client::new();
    client.open(
        URI,
        "fn identity<T>(value: T) -> T { value }\nlet answer = identity(1);\nanswer;\n// comment\n",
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
        "identity<T>: Fn(T) -> T"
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
    client.notify("textDocument/didChange", json!({"textDocument": {"uri": URI, "version": 2}, "contentChanges": [{"text": "let answer = true; answer;"}]}));
    client.diagnostics();
    assert_eq!(
        client.request("textDocument/hover", at(URI, 0, 20))["contents"]["value"],
        "answer: Bool"
    );
    client.close();
}

#[test]
fn output_signatures_coercion_hover_and_never_warning() {
    let mut client = Client::new();
    let diagnostics = client.open(
        URI,
        "println(42);\nfn abort() -> ! { panic(\"stop\"); return; }\n",
    );
    let diagnostics = diagnostics["diagnostics"].as_array().unwrap();
    assert_eq!(diagnostics.iter().filter(|d| d["severity"] == 2).count(), 1);
    let hover = client.request("textDocument/hover", at(URI, 0, 9));
    assert!(hover.to_string().contains("Int"), "{hover}");
    assert!(
        hover.to_string().contains("Coerced to `Display`"),
        "{hover}"
    );
    let hover = client.request("textDocument/hover", at(URI, 0, 2));
    assert!(hover.to_string().contains("...Display"), "{hover}");
    client.close();
}

#[test]
fn hover_shows_source_class_fields_and_methods() {
    let mut client = Client::new();
    client.open(
        URI,
        "class Rect {\n    /// Horizontal size.\n    width: Int,\n}\nimpl Rect {\n    /// Returns the horizontal size.\n    pub fn get_width(self) -> Int { self.width }\n}\nlet rect = Rect { width: 3 };\nlet field = rect.width;\nlet method = rect.get_width();\nclass Box<T> { value: T }\nlet boxed: Box<Int> = Box { value: 4 };\nlet item = boxed.value;\n",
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
        "```compose\nget_width: Fn(Rect) -> Int\n```\n\nReturns the horizontal size."
    );
    assert_eq!(
        client.request("textDocument/hover", at(URI, 10, 21))["contents"]["value"],
        "```compose\nget_width: Fn(Rect) -> Int\n```\n\nReturns the horizontal size."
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
            "uri": URI, "version": 1, "languageId": "compose", "text": "missing;"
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
