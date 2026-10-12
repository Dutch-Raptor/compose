#![doc = include_str!("../README.md")]
mod analysis;
mod positions;
mod workspace;

use analysis::Document;
use compose_library::Library;
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, Response};
use lsp_types::{
    CodeActionKind, CodeActionOptions, CodeActionParams, CodeActionProviderCapability,
    CompletionOptions, CompletionParams, DidChangeTextDocumentParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, DocumentChangeOperation, DocumentChanges, FileOperationFilter,
    FileOperationPattern, FileOperationRegistrationOptions, GotoDefinitionParams, HoverParams,
    HoverProviderCapability, InitializeParams, OneOf, OptionalVersionedTextDocumentIdentifier,
    PositionEncodingKind, PublishDiagnosticsParams, ReferenceParams, RenameFile, RenameFileOptions,
    RenameFilesParams, RenameOptions, RenameParams, ResourceOp, ResourceOperationKind,
    ServerCapabilities, TextDocumentEdit, TextDocumentPositionParams, TextDocumentSyncCapability,
    TextDocumentSyncKind, TextDocumentSyncOptions, TextEdit, Uri, WorkspaceEdit,
    WorkspaceFileOperationsServerCapabilities, WorkspaceServerCapabilities,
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
        document_formatting_provider: Some(OneOf::Left(true)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(vec![".".into()]),
            ..CompletionOptions::default()
        }),
        references_provider: Some(OneOf::Left(true)),
        rename_provider: Some(OneOf::Right(RenameOptions {
            prepare_provider: Some(true),
            work_done_progress_options: lsp_types::WorkDoneProgressOptions::default(),
        })),
        workspace: Some(WorkspaceServerCapabilities {
            file_operations: Some(WorkspaceFileOperationsServerCapabilities {
                did_rename: Some(FileOperationRegistrationOptions {
                    filters: vec![FileOperationFilter {
                        scheme: Some("file".into()),
                        pattern: FileOperationPattern {
                            glob: "**/*".into(),
                            ..FileOperationPattern::default()
                        },
                    }],
                }),
                ..WorkspaceFileOperationsServerCapabilities::default()
            }),
            ..WorkspaceServerCapabilities::default()
        }),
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
        client: ClientSupport::from_initialize(&params),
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

/// Client features that affect the shape of server responses.
struct ClientSupport {
    /// Whether workspace edits may carry document versions.
    versioned_edits: bool,
    /// Whether workspace edits may rename resources.
    resource_renames: bool,
    /// Whether published diagnostics may include related locations.
    related_information: bool,
}

impl ClientSupport {
    /// Derives response constraints from the client's initialization capabilities.
    fn from_initialize(params: &InitializeParams) -> Self {
        let workspace_edit = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.workspace_edit.as_ref());
        Self {
            versioned_edits: workspace_edit
                .and_then(|edit| edit.document_changes)
                .unwrap_or(false),
            resource_renames: workspace_edit
                .and_then(|edit| edit.resource_operations.as_ref())
                .is_some_and(|operations| operations.contains(&ResourceOperationKind::Rename)),
            related_information: params
                .capabilities
                .text_document
                .as_ref()
                .and_then(|document| document.publish_diagnostics.as_ref())
                .and_then(|diagnostics| diagnostics.related_information)
                .unwrap_or(false),
        }
    }

    /// Reports whether a workspace edit may include resource renames.
    const fn supports_resource_renames(&self) -> bool {
        self.versioned_edits && self.resource_renames
    }
}

/// Mutable state for one initialized language-server session.
struct Server {
    /// Currently open documents keyed by their opaque client URI.
    documents: HashMap<Uri, Document>,
    /// Filesystem overlays and project discovery state.
    workspace: workspace::Workspace,
    /// Language definitions supplied to every compiler analysis.
    library: Library,
    /// Negotiated client features that constrain response encoding.
    client: ClientSupport,
}

impl Server {
    /// Rechecks other open file-backed documents after one overlay changes.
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

    /// Dispatches one protocol request without mutating document lifecycle state.
    fn request(&self, request: Request) -> Response {
        let result = match request.method.as_str() {
            "textDocument/formatting" => {
                let params = match parse::<lsp_types::DocumentFormattingParams>(request.params) {
                    Ok(params) => params,
                    Err(error) => {
                        return Response::new_err(
                            request.id,
                            ErrorCode::InvalidParams as i32,
                            error.to_string(),
                        );
                    }
                };
                self.format_document(&params.text_document.uri)
            }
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
            "textDocument/prepareRename" => parse::<TextDocumentPositionParams>(request.params)
                .map(|params| {
                    json!(
                        self.documents
                            .get(&params.text_document.uri)
                            .and_then(|document| document.prepare_rename(params.position))
                    )
                }),
            "textDocument/rename" => {
                parse::<RenameParams>(request.params).and_then(|params| self.rename(params))
            }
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
                        self.client.versioned_edits,
                        self.client.related_information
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
                if request.method == "textDocument/formatting" {
                    -32803
                } else {
                    ErrorCode::InvalidParams as i32
                },
                error.to_string(),
            ),
        }
    }

    /// Formats an open document and returns at most one whole-document edit.
    fn format_document(&self, uri: &Uri) -> serde_json::Result<Value> {
        let Some(document) = self.documents.get(uri) else {
            return Ok(Value::Null);
        };
        let options = workspace::file_path(uri).map_or_else(
            || Ok(compose_format::Options::default()),
            |path| compose_format::options_for_path(&path),
        );
        let formatted = options
            .and_then(|options| compose_format::format(&document.text, options))
            .map_err(|error| <serde_json::Error as serde::de::Error>::custom(error.to_string()))?;
        if formatted == document.text {
            return Ok(json!([]));
        }
        let range = positions::range(&document.text, 0..document.text.len()).ok_or_else(|| {
            <serde_json::Error as serde::de::Error>::custom("document exceeds LSP position limits")
        })?;
        Ok(json!([TextEdit {
            range,
            new_text: formatted
        }]))
    }

    /// Builds text and optional resource edits for a semantic rename.
    fn rename(&self, params: RenameParams) -> serde_json::Result<Value> {
        let position = params.text_document_position;
        let Some(document) = self.documents.get(&position.text_document.uri) else {
            return Ok(Value::Null);
        };
        if !document.valid_identifier(&params.new_name) {
            return Err(<serde_json::Error as serde::de::Error>::custom(
                "new name must be a Compose identifier, excluding keywords, `_`, and reserved receiver/module names",
            ));
        }
        let Some(locations) = document.rename_locations(position.position) else {
            return Ok(Value::Null);
        };
        let renames = document
            .module_renames(position.position, &params.new_name)
            .map_err(<serde_json::Error as serde::de::Error>::custom)?;
        if !(renames.is_empty() || self.client.supports_resource_renames()) {
            return Err(<serde_json::Error as serde::de::Error>::custom(
                "module rename requires workspaceEdit.documentChanges and the rename resource operation",
            ));
        }
        let field = document.rename_is_field(position.position);
        let mut changes = std::collections::BTreeMap::<String, (Uri, Vec<TextEdit>)>::new();
        for location in locations {
            let edit = document.rename_edit(&location, &params.new_name, field);
            changes
                .entry(location.uri.as_str().to_owned())
                .or_insert_with(|| (location.uri, Vec::new()))
                .1
                .push(edit);
        }
        let edit = if self.client.versioned_edits {
            let edits: Vec<_> = changes
                .into_values()
                .map(|(uri, edits)| TextDocumentEdit {
                    text_document: OptionalVersionedTextDocumentIdentifier {
                        version: self.documents.get(&uri).map(|document| document.version),
                        uri,
                    },
                    edits: edits.into_iter().map(OneOf::Left).collect(),
                })
                .collect();
            WorkspaceEdit {
                document_changes: Some(if renames.is_empty() {
                    DocumentChanges::Edits(edits)
                } else {
                    let mut operations: Vec<_> = edits
                        .into_iter()
                        .map(DocumentChangeOperation::Edit)
                        .collect();
                    // Apply text edits using the old URIs before moving resources.
                    operations.extend(renames.into_iter().map(|(old_uri, new_uri)| {
                        DocumentChangeOperation::Op(ResourceOp::Rename(RenameFile {
                            old_uri,
                            new_uri,
                            options: Some(RenameFileOptions {
                                overwrite: Some(false),
                                ignore_if_exists: Some(false),
                            }),
                            annotation_id: None,
                        }))
                    }));
                    DocumentChanges::Operations(operations)
                }),
                ..WorkspaceEdit::default()
            }
        } else {
            WorkspaceEdit {
                changes: Some(changes.into_values().collect()),
                ..WorkspaceEdit::default()
            }
        };
        Ok(json!(edit))
    }

    /// Rebinds open buffers and project graphs after client-applied file moves.
    fn rename_files(&mut self, connection: &Connection, params: &RenameFilesParams) -> Result<()> {
        let mut buffers = Vec::new();
        for document in self.documents.values() {
            let mut uri = document.uri.clone();
            for rename in &params.files {
                let old = rename.old_uri.trim_end_matches('/');
                let suffix = uri.as_str().strip_prefix(old);
                if let Some(suffix) =
                    suffix.filter(|suffix| suffix.is_empty() || suffix.starts_with('/'))
                {
                    uri = format!("{}{suffix}", rename.new_uri.trim_end_matches('/')).parse()?;
                }
            }
            if uri != document.uri {
                Self::send_diagnostics(
                    connection,
                    PublishDiagnosticsParams::new(document.uri.clone(), vec![], None),
                )?;
            }
            buffers.push((uri, document.version, document.text.clone()));
        }
        buffers.sort_by(|left, right| left.0.as_str().cmp(right.0.as_str()));
        // Rebuild path identities and disk snapshots after file/folder
        // moves, installing every unsaved buffer before any analysis.
        self.workspace = workspace::Workspace::default();
        for (uri, _, text) in &buffers {
            self.workspace.update(uri, text)?;
        }
        self.documents.clear();
        for (uri, version, text) in buffers {
            let document = self
                .workspace
                .document(uri.clone(), version, text, &self.library)?;
            self.publish(connection, &document)?;
            self.documents.insert(uri, document);
        }
        Ok(())
    }

    /// Applies one document/workspace lifecycle notification.
    fn notification(&mut self, connection: &Connection, notification: Notification) -> Result<()> {
        match notification.method.as_str() {
            "workspace/didRenameFiles" => {
                let params = parse(notification.params)?;
                self.rename_files(connection, &params)?;
            }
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

    /// Publishes the current diagnostics for one checked document.
    fn publish(&self, connection: &Connection, document: &Document) -> Result<()> {
        Self::send_diagnostics(
            connection,
            PublishDiagnosticsParams::new(
                document.uri.clone(),
                document.diagnostics(self.client.related_information),
                Some(document.version),
            ),
        )
    }

    /// Sends a diagnostics notification over the session transport.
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

/// Deserializes typed protocol parameters from a request or notification payload.
fn parse<T: DeserializeOwned>(value: Value) -> serde_json::Result<T> {
    serde_json::from_value(value)
}
