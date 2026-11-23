//! A `Session` answers protocol messages directly, with no transport or threads.
#![allow(
    clippy::panic,
    reason = "unexpected message shapes fail the test immediately"
)]

use compose_lsp::{Message, Session};
use compose_syntax::NoFiles;
use lsp_server::{Notification, Request, RequestId};
use serde_json::{Value, json};
use std::sync::Arc;

fn request(id: i32, method: &str, params: Value) -> Message {
    Message::Request(Request::new(RequestId::from(id), method.into(), params))
}

fn notification(method: &str, params: Value) -> Message {
    Message::Notification(Notification::new(method.into(), params))
}

fn initialize(session: &mut Session) {
    let replies = session.handle(request(1, "initialize", json!({"capabilities": {}})));
    let [Message::Response(response)] = replies.as_slice() else {
        panic!("expected one initialize response, got {replies:?}");
    };
    assert!(response.error.is_none());
    assert!(
        session
            .handle(notification("initialized", json!({})))
            .is_empty()
    );
}

#[test]
fn requests_before_initialize_are_rejected() {
    let mut session = Session::new(Arc::new(NoFiles));
    let replies = session.handle(request(1, "textDocument/hover", json!({})));
    let [Message::Response(response)] = replies.as_slice() else {
        panic!("expected one response, got {replies:?}");
    };
    assert_eq!(
        response.error.as_ref().map(|error| error.code),
        Some(lsp_server::ErrorCode::ServerNotInitialized as i32)
    );
}

#[test]
fn opening_a_document_returns_its_diagnostics() {
    let mut session = Session::new(Arc::new(NoFiles));
    initialize(&mut session);
    let replies = session.handle(notification(
        "textDocument/didOpen",
        json!({"textDocument": {
            "uri": "untitled:main.cmps", "languageId": "compose", "version": 1,
            "text": "fn main() { missing; }"
        }}),
    ));
    let [Message::Notification(diagnostics)] = replies.as_slice() else {
        panic!("expected one diagnostics notification, got {replies:?}");
    };
    assert_eq!(diagnostics.method, "textDocument/publishDiagnostics");
    assert!(
        diagnostics.params["diagnostics"]
            .as_array()
            .is_some_and(|errors| !errors.is_empty())
    );
}

#[test]
fn exit_reports_whether_shutdown_came_first() {
    let mut orderly = Session::new(Arc::new(NoFiles));
    initialize(&mut orderly);
    assert!(orderly.exit_status().is_none());
    orderly.handle(request(2, "shutdown", Value::Null));
    orderly.handle(notification("exit", Value::Null));
    assert_eq!(orderly.exit_status(), Some(Ok(())));

    let mut abrupt = Session::new(Arc::new(NoFiles));
    initialize(&mut abrupt);
    abrupt.handle(notification("exit", Value::Null));
    assert!(matches!(abrupt.exit_status(), Some(Err(_))));
}

#[test]
fn semantic_tokens_classify_an_open_document() {
    let mut session = Session::new(Arc::new(NoFiles));
    let replies = session.handle(request(1, "initialize", json!({"capabilities": {}})));
    let [Message::Response(response)] = replies.as_slice() else {
        panic!("expected one initialize response, got {replies:?}");
    };
    let legend = &response.result.as_ref().map(|result| {
        result["capabilities"]["semanticTokensProvider"]["legend"]["tokenTypes"].clone()
    });
    assert_eq!(
        legend.as_ref().map(|types| types[10].clone()),
        Some(json!("function"))
    );
    session.handle(notification("initialized", json!({})));
    session.handle(notification(
        "textDocument/didOpen",
        json!({"textDocument": {
            "uri": "untitled:main.cmps", "languageId": "compose", "version": 1,
            "text": "fn main() {}"
        }}),
    ));
    let replies = session.handle(request(
        2,
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": "untitled:main.cmps"}}),
    ));
    let [Message::Response(response)] = replies.as_slice() else {
        panic!("expected one response, got {replies:?}");
    };
    // `fn` is a keyword at 0:0; `main` is a declared function three columns on.
    assert_eq!(
        response
            .result
            .as_ref()
            .map(|result| result["data"].clone()),
        Some(json!([0, 0, 2, 0, 0, 0, 3, 4, 10, 1]))
    );
}

#[test]
fn diagnostic_report_renders_like_the_cli() {
    let mut session = Session::new(Arc::new(NoFiles));
    initialize(&mut session);
    session.handle(notification(
        "textDocument/didOpen",
        json!({"textDocument": {
            "uri": "untitled:main.cmps", "languageId": "compose", "version": 1,
            "text": "fn main() { missing; }"
        }}),
    ));
    let replies = session.handle(request(
        2,
        "compose/diagnosticReport",
        json!({"textDocument": {"uri": "untitled:main.cmps"}}),
    ));
    let [Message::Response(response)] = replies.as_slice() else {
        panic!("expected one response, got {replies:?}");
    };
    let Some(report) = &response.result else {
        panic!("expected a report, got {response:?}");
    };
    assert_eq!(report["name"], "main.cmps");
    let diagnostic = &report["diagnostics"][0];
    assert_eq!(diagnostic["severity"], 1);
    assert_eq!(
        diagnostic["range"],
        json!({"start": {"line": 0, "character": 12}, "end": {"line": 0, "character": 19}})
    );
    let segments = diagnostic["segments"]
        .as_array()
        .cloned()
        .unwrap_or_default();
    let text: String = segments
        .iter()
        .filter_map(|segment| segment[1].as_str())
        .collect();
    assert_eq!(segments[0], json!(["error", "error"]));
    assert!(text.contains("┌─ main.cmps:1:13"), "{text}");
    assert!(
        segments
            .iter()
            .any(|segment| segment == &json!(["line-number", "1"])),
        "{segments:?}"
    );
}
