//! A small, synchronous LSP adapter over Compose's static checker.
mod analysis;
mod positions;
mod workspace;

use analysis::Document;
use compose_library::Library;
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, Response};
use lsp_types::{
    CodeActionKind, CodeActionOptions, CodeActionParams, CodeActionProviderCapability,
    CompletionOptions, CompletionParams, DidChangeTextDocumentParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, GotoDefinitionParams, HoverParams, HoverProviderCapability,
    InitializeParams, OneOf, PositionEncodingKind, PublishDiagnosticsParams, ReferenceParams,
    ServerCapabilities, TextDocumentSyncCapability, TextDocumentSyncKind, TextDocumentSyncOptions,
    Uri,
};
use serde::de::DeserializeOwned;
use serde_json::{Value, json};
use std::collections::HashMap;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

/// Serve one LSP session. Compiler state stays on this thread; transport I/O is
/// handled by `lsp-server`. Documents are checked independently and never run.
///
/// # Errors
/// Returns an error on transport failure or an invalid session lifecycle.
pub fn run(connection: &Connection) -> Result<()> {
    let (id, params) = connection.initialize_start()?;
    let params: InitializeParams = serde_json::from_value(params)?;
    let capabilities = ServerCapabilities {
        position_encoding: Some(PositionEncodingKind::UTF16),
        text_document_sync: Some(TextDocumentSyncCapability::Options(
            TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(TextDocumentSyncKind::INCREMENTAL),
                ..TextDocumentSyncOptions::default()
            },
        )),
        definition_provider: Some(OneOf::Left(true)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(vec![".".into()]),
            ..CompletionOptions::default()
        }),
        references_provider: Some(OneOf::Left(true)),
        code_action_provider: Some(CodeActionProviderCapability::Options(CodeActionOptions {
            code_action_kinds: Some(vec![CodeActionKind::QUICKFIX]),
            resolve_provider: Some(false),
            ..CodeActionOptions::default()
        })),
        ..ServerCapabilities::default()
    };
    connection.initialize_finish(
        id,
        json!({
            "capabilities": capabilities,
            "serverInfo": { "name": "compose-lsp", "version": env!("CARGO_PKG_VERSION") }
        }),
    )?;
    let mut server = Server {
        documents: HashMap::new(),
        workspace: workspace::Workspace::default(),
        library: Library::default(),
        versioned_edits: params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|w| w.workspace_edit.as_ref())
            .and_then(|w| w.document_changes)
            .unwrap_or(false),
        related_information: params
            .capabilities
            .text_document
            .as_ref()
            .and_then(|t| t.publish_diagnostics.as_ref())
            .and_then(|d| d.related_information)
            .unwrap_or(false),
    };
    let mut shutdown = false;
    for message in &connection.receiver {
        match message {
            Message::Request(request) => {
                let response = if shutdown {
                    Response::new_err(
                        request.id,
                        ErrorCode::InvalidRequest as i32,
                        "server has shut down".into(),
                    )
                } else if request.method == "shutdown" {
                    shutdown = true;
                    Response::new_ok(request.id, Value::Null)
                } else {
                    server.request(request)
                };
                connection.sender.send(Message::Response(response))?;
            }
            Message::Notification(notification) if notification.method == "exit" => {
                return if shutdown {
                    Ok(())
                } else {
                    Err("exit received before shutdown".into())
                };
            }
            Message::Notification(notification) if !shutdown => {
                if let Err(error) = server.notification(connection, notification) {
                    connection
                        .sender
                        .send(Message::Notification(Notification::new(
                            "window/logMessage".into(),
                            json!({ "type": 1, "message": error.to_string() }),
                        )))?;
                }
            }
            Message::Notification(_) | Message::Response(_) => {}
        }
    }
    if shutdown {
        Ok(())
    } else {
        Err("client disconnected without shutdown".into())
    }
}

struct Server {
    documents: HashMap<Uri, Document>,
    workspace: workspace::Workspace,
    library: Library,
    versioned_edits: bool,
    related_information: bool,
}

impl Server {
    fn refresh_program_documents(&mut self, connection: &Connection, changed: &Uri) -> Result<()> {
        let mut documents: Vec<_> = self
            .documents
            .values()
            .filter(|document| &document.uri != changed && self.workspace.is_file(&document.uri))
            .map(|document| {
                (
                    document.uri.clone(),
                    document.version,
                    document.text.clone(),
                )
            })
            .collect();
        documents.sort_by(|left, right| left.0.as_str().cmp(right.0.as_str()));
        for (uri, version, text) in documents {
            let document = self
                .workspace
                .document(uri.clone(), version, text, &self.library)?;
            self.publish(connection, &document)?;
            self.documents.insert(uri, document);
        }
        Ok(())
    }

    fn request(&self, request: Request) -> Response {
        let result = match request.method.as_str() {
            "textDocument/completion" => parse::<CompletionParams>(request.params).map(|params| {
                let position = params.text_document_position;
                json!(
                    self.documents
                        .get(&position.text_document.uri)
                        .map_or_else(Vec::new, |document| document.completion(position.position))
                )
            }),
            "textDocument/hover" => parse::<HoverParams>(request.params).map(|params| {
                let position = params.text_document_position_params;
                json!(
                    self.documents
                        .get(&position.text_document.uri)
                        .and_then(|document| document.hover(position.position))
                )
            }),
            "textDocument/definition" => {
                parse::<GotoDefinitionParams>(request.params).map(|params| {
                    let position = params.text_document_position_params;
                    json!(
                        self.documents
                            .get(&position.text_document.uri)
                            .and_then(|document| document.definition(position.position))
                    )
                })
            }
            "textDocument/references" => parse::<ReferenceParams>(request.params).map(|params| {
                json!(
                    self.documents
                        .get(&params.text_document_position.text_document.uri)
                        .map_or_else(Vec::new, |document| document.references(
                            params.text_document_position.position,
                            params.context.include_declaration
                        ))
                )
            }),
            "textDocument/codeAction" => parse::<CodeActionParams>(request.params).map(|params| {
                if params.context.only.as_ref().is_some_and(|kinds| {
                    !kinds
                        .iter()
                        .any(|kind| kind.as_str().is_empty() || kind == &CodeActionKind::QUICKFIX)
                }) {
                    return json!([]);
                }
                json!(self.documents.get(&params.text_document.uri).map_or_else(
                    Vec::new,
                    |document| document.code_actions(
                        params.range,
                        self.versioned_edits,
                        self.related_information
                    )
                ))
            }),
            _ => {
                return Response::new_err(
                    request.id,
                    ErrorCode::MethodNotFound as i32,
                    format!("unsupported request: {}", request.method),
                );
            }
        };
        match result {
            Ok(value) => Response::new_ok(request.id, value),
            Err(error) => Response::new_err(
                request.id,
                ErrorCode::InvalidParams as i32,
                error.to_string(),
            ),
        }
    }

    fn notification(&mut self, connection: &Connection, notification: Notification) -> Result<()> {
        match notification.method.as_str() {
            "textDocument/didOpen" => {
                let params: DidOpenTextDocumentParams = parse(notification.params)?;
                let text = params.text_document;
                let document = self.workspace.document(
                    text.uri.clone(),
                    text.version,
                    text.text,
                    &self.library,
                )?;
                self.publish(connection, &document)?;
                self.documents.insert(text.uri.clone(), document);
                self.refresh_program_documents(connection, &text.uri)?;
            }
            "textDocument/didChange" => {
                let params: DidChangeTextDocumentParams = parse(notification.params)?;
                let Some(previous) = self.documents.get(&params.text_document.uri) else {
                    return Ok(());
                };
                if params.text_document.version <= previous.version {
                    return Ok(());
                }
                let mut text = previous.text.clone();
                for change in params.content_changes {
                    if let Some(range) = change.range {
                        let start =
                            positions::offset(&text, range.start).ok_or("invalid edit start")?;
                        let end = positions::offset(&text, range.end).ok_or("invalid edit end")?;
                        if start > end {
                            return Err("reversed edit range".into());
                        }
                        text.replace_range(start..end, &change.text);
                    } else {
                        text = change.text;
                    }
                }
                let document = self.workspace.document(
                    params.text_document.uri.clone(),
                    params.text_document.version,
                    text,
                    &self.library,
                )?;
                self.publish(connection, &document)?;
                self.documents
                    .insert(params.text_document.uri.clone(), document);
                self.refresh_program_documents(connection, &params.text_document.uri)?;
            }
            "textDocument/didClose" => {
                let params: DidCloseTextDocumentParams = parse(notification.params)?;
                self.documents.remove(&params.text_document.uri);
                self.workspace.close(&params.text_document.uri)?;
                Self::send_diagnostics(
                    connection,
                    PublishDiagnosticsParams::new(params.text_document.uri.clone(), vec![], None),
                )?;
                self.refresh_program_documents(connection, &params.text_document.uri)?;
            }
            // No work is queued: cancellation and optional client notifications
            // require no state changes in this synchronous implementation.
            _ => {}
        }
        Ok(())
    }

    fn publish(&self, connection: &Connection, document: &Document) -> Result<()> {
        Self::send_diagnostics(
            connection,
            PublishDiagnosticsParams::new(
                document.uri.clone(),
                document.diagnostics(self.related_information),
                Some(document.version),
            ),
        )
    }

    fn send_diagnostics(connection: &Connection, params: PublishDiagnosticsParams) -> Result<()> {
        connection
            .sender
            .send(Message::Notification(Notification::new(
                "textDocument/publishDiagnostics".into(),
                params,
            )))?;
        Ok(())
    }
}

fn parse<T: DeserializeOwned>(value: Value) -> serde_json::Result<T> {
    serde_json::from_value(value)
}
