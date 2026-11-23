//! The Compose language server, compiled to WebAssembly for the browser.
//!
//! The playground runs a [`LanguageServer`] inside a Web Worker and exchanges
//! JSON-RPC message strings with the editor over `postMessage`. Nothing here
//! touches the network, the platform clock, or a file system: the session sees
//! only the documents the editor opens, through [`NoFiles`].
//!
//! The same module exports [`highlight`], so pages can color static code with
//! the classifier the editor uses.

use compose_lsp::{Message, Session};
use compose_syntax::{NoFiles, Source};
use serde_json::{Value, json};
use std::sync::Arc;
use wasm_bindgen::prelude::wasm_bindgen;

/// Routes Rust panics to `console.error` so a trapped worker reports why.
#[wasm_bindgen(start)]
pub fn start() {
    console_error_panic_hook::set_once();
}

/// One language-server session over in-editor documents only.
#[wasm_bindgen]
pub struct LanguageServer {
    /// Protocol state and analysis for the open documents.
    session: Session,
}

impl Default for LanguageServer {
    fn default() -> Self {
        Self::new()
    }
}

#[wasm_bindgen]
impl LanguageServer {
    /// Creates a session awaiting the client's `initialize` request.
    #[wasm_bindgen(constructor)]
    #[must_use]
    pub fn new() -> Self {
        Self {
            session: Session::new(Arc::new(NoFiles)),
        }
    }

    /// Handles one JSON-RPC message and returns the JSON array of replies.
    ///
    /// Replies include responses, diagnostics notifications, and requests the
    /// server sends to the client. A message that is not valid JSON-RPC yields
    /// a parse-error response, as a JSON-RPC peer would send.
    #[must_use]
    pub fn handle(&mut self, message: &str) -> String {
        let replies = match serde_json::from_str::<Message>(message) {
            Ok(message) => self
                .session
                .handle(message)
                .into_iter()
                .map(envelope)
                .collect(),
            Err(error) => vec![json!({
                "jsonrpc": "2.0",
                "id": null,
                "error": {"code": -32700, "message": error.to_string()},
            })],
        };
        Value::Array(replies).to_string()
    }

    /// Reports whether the client has sent `exit`, after which the host should
    /// discard this session.
    #[must_use]
    pub fn exited(&self) -> bool {
        self.session.exit_status().is_some()
    }
}

/// Serializes a server message with the `jsonrpc` version field the wire
/// format requires.
fn envelope(message: Message) -> Value {
    let mut value = serde_json::to_value(message).unwrap_or(Value::Null);
    if let Value::Object(fields) = &mut value {
        fields.insert("jsonrpc".into(), json!("2.0"));
    }
    value
}

/// Classifies `text` and returns a JSON array of `[start, end, tag, declaration]`
/// entries, with ranges in UTF-16 code units for direct use on JavaScript strings.
#[wasm_bindgen]
#[must_use]
pub fn highlight(text: &str) -> String {
    let source = Source::from_string("highlight.cmps", text);
    let mut utf16 = Utf16Offsets::new(text);
    let tokens: Vec<Value> = compose_syntax::highlight(source.root_node())
        .into_iter()
        .map(|highlight| {
            json!([
                utf16.at(highlight.range.start),
                utf16.at(highlight.range.end),
                highlight.tag.name(),
                highlight.declaration,
            ])
        })
        .collect();
    Value::Array(tokens).to_string()
}

/// Converts increasing UTF-8 byte offsets to UTF-16 offsets in one pass.
struct Utf16Offsets<'a> {
    /// The text being measured.
    text: &'a str,
    /// Byte offset reached so far.
    byte: usize,
    /// UTF-16 offset of `byte`.
    unit: usize,
}

impl<'a> Utf16Offsets<'a> {
    /// Starts measuring `text` from its beginning.
    const fn new(text: &'a str) -> Self {
        Self {
            text,
            byte: 0,
            unit: 0,
        }
    }

    /// Returns the UTF-16 offset of `byte`, which must not precede the
    /// previous call's offset.
    fn at(&mut self, byte: usize) -> usize {
        self.unit += self.text[self.byte..byte].encode_utf16().count();
        self.byte = byte;
        self.unit
    }
}

#[cfg(test)]
#[allow(
    clippy::unwrap_used,
    reason = "replies are produced by this crate and are known to be valid JSON"
)]
mod tests {
    use super::*;

    #[test]
    fn handles_json_rpc_strings() {
        let mut server = LanguageServer::new();
        let replies: Value = serde_json::from_str(&server.handle(
            r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#,
        ))
        .unwrap();
        assert_eq!(replies[0]["jsonrpc"], "2.0");
        assert_eq!(replies[0]["id"], 1);
        assert!(replies[0]["result"]["capabilities"].is_object());
        assert!(!server.exited());

        let replies: Value = serde_json::from_str(&server.handle("not json")).unwrap();
        assert_eq!(replies[0]["error"]["code"], -32700);
    }

    #[test]
    fn highlight_ranges_are_utf16() {
        let tokens: Value = serde_json::from_str(&highlight("fn é() { \"😀\" }")).unwrap();
        assert_eq!(tokens[0], json!([0, 2, "keyword", false]));
        assert_eq!(tokens[1], json!([3, 4, "function", true]));
        assert_eq!(tokens[2], json!([9, 13, "string", false]));
    }
}
