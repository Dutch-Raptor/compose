//! The `compose lsp` subcommand serves the language server over stdio.
#![allow(
    clippy::panic,
    clippy::unwrap_used,
    reason = "closed wire messages fail the test immediately"
)]

use lsp_server::{Message, Notification, Request};
use serde_json::{Value, json};
use std::time::Duration;

const URI: &str = "file:///test.cmps";

#[test]
fn executable_speaks_framed_stdio_without_stdout_noise() {
    use std::io::BufReader;
    use std::process::{Command, Stdio};
    let mut child = Command::new(env!("CARGO_BIN_EXE_compose"))
        .arg("lsp")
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
