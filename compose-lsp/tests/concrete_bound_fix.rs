#![allow(
    clippy::panic,
    clippy::unwrap_used,
    reason = "wire-protocol fixtures fail immediately when their closed setup assumptions break"
)]

use lsp_server::{Connection, Message, Notification, Request};
use serde_json::{Value, json};
use std::time::Duration;

fn receive(connection: &Connection) -> Message {
    connection
        .receiver
        .recv_timeout(Duration::from_secs(10))
        .expect("LSP response")
}

fn request(connection: &Connection, id: i32, method: &str, params: Value) -> Value {
    connection
        .sender
        .send(Message::Request(Request::new(
            id.into(),
            method.into(),
            params,
        )))
        .unwrap();
    let Message::Response(response) = receive(connection) else {
        panic!("expected response")
    };
    assert!(response.error.is_none(), "{:?}", response.error);
    response.result.unwrap()
}

fn notify(connection: &Connection, method: &str, params: Value) {
    connection
        .sender
        .send(Message::Notification(Notification::new(
            method.into(),
            params,
        )))
        .unwrap();
}

#[test]
fn concrete_bound_code_action_inserts_the_qualifier_and_clears_the_error() {
    let (server, client) = Connection::memory();
    let thread = std::thread::spawn(move || {
        compose_lsp::serve(
            std::sync::Arc::new(compose_project::DiskFiles),
            server.receiver.iter(),
            |message| server.sender.send(message),
        )
        .unwrap();
    });
    request(
        &client,
        1,
        "initialize",
        json!({"capabilities": {"workspace": {"workspaceEdit": {"documentChanges": true}}}}),
    );
    notify(&client, "initialized", json!({}));
    let uri = "untitled:concrete-bound.cmps";
    let text = "fn convert<T,U>(value:T)->U where U: Display + From<T> { U::from(value) }";
    notify(
        &client,
        "textDocument/didOpen",
        json!({"textDocument": {"uri": uri, "languageId": "compose", "version": 1, "text": text}}),
    );
    let Message::Notification(published) = receive(&client) else {
        panic!("expected diagnostics")
    };
    let diagnostics = published.params["diagnostics"].as_array().unwrap();
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0]["code"], "E0401");
    assert!(
        diagnostics[0]["message"]
            .as_str()
            .unwrap()
            .contains("Add `concrete` to also access concrete members")
    );
    let actions = request(
        &client,
        2,
        "textDocument/codeAction",
        json!({
            "textDocument": {"uri": uri}, "range": diagnostics[0]["range"], "context": {"diagnostics": diagnostics}
        }),
    );
    let action = actions
        .as_array()
        .unwrap()
        .iter()
        .find(|action| action["title"] == "require `U: concrete From<T>`")
        .expect("concrete bound quick fix");
    assert_eq!(action["kind"], "quickfix");
    let changes = action["edit"]["documentChanges"].as_array().unwrap();
    assert_eq!(changes.len(), 1);
    assert_eq!(changes[0]["textDocument"]["uri"], uri);
    assert_eq!(changes[0]["textDocument"]["version"], 1);
    let edits = changes[0]["edits"].as_array().unwrap();
    assert_eq!(edits.len(), 1);
    assert_eq!(edits[0]["newText"], "concrete From<T>");
    let position = text.find("From<T>").unwrap();
    let expected = json!({"line": 0, "character": position});
    assert_eq!(edits[0]["range"]["start"], expected);
    assert_eq!(
        edits[0]["range"]["end"],
        json!({"line": 0, "character": position + "From<T>".len()})
    );
    let mut repaired = text.to_owned();
    repaired.replace_range(
        position..position + "From<T>".len(),
        edits[0]["newText"].as_str().unwrap(),
    );
    notify(
        &client,
        "textDocument/didChange",
        json!({"textDocument": {"uri": uri, "version": 2}, "contentChanges": [{"text": repaired}]}),
    );
    let Message::Notification(published) = receive(&client) else {
        panic!("expected diagnostics after fix")
    };
    assert_eq!(published.params["diagnostics"], json!([]));
    request(&client, 3, "shutdown", Value::Null);
    notify(&client, "exit", Value::Null);
    thread.join().unwrap();
}
