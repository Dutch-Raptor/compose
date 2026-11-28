#![doc = include_str!("../README.md")]
mod analysis;
mod positions;
mod report;
mod tokens;
mod workspace;

use analysis::Document;
use compose_library::Library;
use compose_syntax::Vfs;
pub use lsp_server::Message;
use lsp_server::{ErrorCode, Notification, Request, Response};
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
use std::sync::Arc;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error + Send + Sync>>;

/// Builds the capabilities this server advertises in its `initialize` response.
fn capabilities() -> ServerCapabilities {
    ServerCapabilities {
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
        semantic_tokens_provider: Some(
            lsp_types::SemanticTokensOptions {
                legend: tokens::legend(),
                full: Some(lsp_types::SemanticTokensFullOptions::Bool(true)),
                ..lsp_types::SemanticTokensOptions::default()
            }
            .into(),
        ),
        code_action_provider: Some(CodeActionProviderCapability::Options(CodeActionOptions {
            code_action_kinds: Some(vec![CodeActionKind::QUICKFIX]),
            resolve_provider: Some(false),
            ..CodeActionOptions::default()
        })),
        ..ServerCapabilities::default()
    }
}

/// Lifecycle position of a [`Session`] within the LSP protocol.
enum Phase {
    /// Waiting for the client's `initialize` request.
    Uninitialized,
    /// Serving requests and notifications.
    Running(Box<Server>),
    /// `shutdown` was acknowledged; only `exit` remains meaningful.
    ShutDown,
    /// `exit` was received; the host should close its transport.
    Exited(std::result::Result<(), String>),
}

/// One language-server session with no transport of its own.
///
/// The host reads protocol messages from wherever its client lives, passes each
/// to [`Session::handle`], and delivers the returned messages in order. Stdio
/// servers, browser workers, and tests drive the same session, so the language
/// server performs no I/O beyond what the host does with the messages.
pub struct Session {
    /// Host file system for saved files that are not open in the editor.
    files: Arc<dyn Vfs>,
    /// Current protocol phase, owning the server state once initialized.
    phase: Phase,
}

impl Session {
    /// Creates a session awaiting the client's `initialize` request.
    ///
    /// Saved files outside the editor are read through `files`. Hosts without
    /// files, such as a single-document browser playground, pass
    /// [`NoFiles`](compose_syntax::NoFiles).
    #[must_use]
    pub fn new(files: Arc<dyn Vfs>) -> Self {
        Self {
            files,
            phase: Phase::Uninitialized,
        }
    }

    /// Reports how the session ended once the client sent `exit`.
    ///
    /// Returns `None` while the session is live. An error means `exit` arrived
    /// before `shutdown`.
    #[must_use]
    pub fn exit_status(&self) -> Option<std::result::Result<(), &str>> {
        match &self.phase {
            Phase::Exited(status) => Some(status.as_ref().copied().map_err(String::as_str)),
            _ => None,
        }
    }

    /// Applies one incoming message and returns the messages to send in reply.
    ///
    /// Responses to the client's requests and server-initiated notifications such
    /// as diagnostics are returned together, in the order they must be sent.
    pub fn handle(&mut self, message: Message) -> Vec<Message> {
        let mut outbox = Outbox::default();
        match message {
            Message::Request(request) => {
                let response = self.request(request);
                outbox.messages.push(Message::Response(response));
            }
            Message::Notification(notification) if notification.method == "exit" => {
                self.phase = Phase::Exited(if matches!(self.phase, Phase::ShutDown) {
                    Ok(())
                } else {
                    Err("exit received before shutdown".into())
                });
            }
            Message::Notification(notification) => {
                if let Phase::Running(server) = &mut self.phase
                    && let Err(error) = server.notification(&mut outbox, notification)
                {
                    outbox
                        .messages
                        .push(Message::Notification(Notification::new(
                            "window/logMessage".into(),
                            json!({ "type": 1, "message": error.to_string() }),
                        )));
                }
            }
            Message::Response(_) => {}
        }
        outbox.messages
    }

    /// Answers one request according to the session's protocol phase.
    fn request(&mut self, request: Request) -> Response {
        match &self.phase {
            Phase::Uninitialized if request.method == "initialize" => {
                match parse::<InitializeParams>(request.params) {
                    Ok(params) => {
                        self.phase = Phase::Running(Box::new(Server {
                            documents: HashMap::new(),
                            workspace: workspace::Workspace::new(self.files.clone()),
                            library: Library::default(),
                            client: ClientSupport::from_initialize(&params),
                        }));
                        Response::new_ok(
                            request.id,
                            json!({
                                "capabilities": capabilities(),
                                "serverInfo": {
                                    "name": "compose-lsp",
                                    "version": env!("CARGO_PKG_VERSION")
                                }
                            }),
                        )
                    }
                    Err(error) => Response::new_err(
                        request.id,
                        ErrorCode::InvalidParams as i32,
                        error.to_string(),
                    ),
                }
            }
            Phase::Uninitialized => Response::new_err(
                request.id,
                ErrorCode::ServerNotInitialized as i32,
                "server is not initialized".into(),
            ),
            Phase::Running(_) if request.method == "shutdown" => {
                self.phase = Phase::ShutDown;
                Response::new_ok(request.id, Value::Null)
            }
            Phase::Running(_) if request.method == "initialize" => Response::new_err(
                request.id,
                ErrorCode::InvalidRequest as i32,
                "server is already initialized".into(),
            ),
            Phase::Running(server) => server.request(request),
            Phase::ShutDown | Phase::Exited(_) => Response::new_err(
                request.id,
                ErrorCode::InvalidRequest as i32,
                "server has shut down".into(),
            ),
        }
    }
}

/// Serves a session over a blocking message transport until the client exits.
///
/// Saved files are read through `files`, `incoming` yields client messages,
/// and `send` delivers server messages. Hosts
/// with their own event loop, such as a browser worker, call [`Session::handle`]
/// directly instead.
///
/// # Errors
/// Returns an error when sending fails, when `exit` arrives before `shutdown`,
/// or when the client disconnects without `exit`.
pub fn serve<E>(
    files: Arc<dyn Vfs>,
    incoming: impl IntoIterator<Item = Message>,
    mut send: impl FnMut(Message) -> std::result::Result<(), E>,
) -> Result<()>
where
    E: std::error::Error + Send + Sync + 'static,
{
    let mut session = Session::new(files);
    for message in incoming {
        for reply in session.handle(message) {
            send(reply)?;
        }
        if let Some(status) = session.exit_status() {
            return status.map_err(Into::into);
        }
    }
    Err("client disconnected without exit".into())
}

/// Server messages produced while handling one client message.
#[derive(Default)]
struct Outbox {
    /// Messages in the order they must be sent.
    messages: Vec<Message>,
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
    fn refresh_program_documents(&mut self, outbox: &mut Outbox, changed: &Uri) -> Result<()> {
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
            self.publish(outbox, &document);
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
            "textDocument/references" => {
                parse::<ReferenceParams>(request.params).map(|params| self.references(&params))
            }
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
            "textDocument/semanticTokens/full" => {
                parse::<lsp_types::SemanticTokensParams>(request.params).map(|params| {
                    json!(
                        self.documents
                            .get(&params.text_document.uri)
                            .map(analysis::Document::semantic_tokens)
                    )
                })
            }
            // Compose extension: the document's diagnostics as `compose check` renders
            // them, with the same parameters as `textDocument/diagnostic`.
            "compose/diagnosticReport" => {
                parse::<lsp_types::DocumentDiagnosticParams>(request.params).map(|params| {
                    json!(
                        self.documents
                            .get(&params.text_document.uri)
                            .map(|document| document.report(&self.library))
                    )
                })
            }
            "textDocument/codeAction" => {
                parse::<CodeActionParams>(request.params).map(|params| self.code_actions(&params))
            }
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

    /// Lists the references to the symbol at a position in an open document.
    fn references(&self, params: &ReferenceParams) -> Value {
        json!(
            self.documents
                .get(&params.text_document_position.text_document.uri)
                .map_or_else(Vec::new, |document| document.references(
                    params.text_document_position.position,
                    params.context.include_declaration
                ))
        )
    }

    /// Lists the quick fixes in a range of an open document, or none when the client
    /// asked only for kinds other than quick fixes.
    fn code_actions(&self, params: &CodeActionParams) -> Value {
        if params.context.only.as_ref().is_some_and(|kinds| {
            !kinds
                .iter()
                .any(|kind| kind.as_str().is_empty() || kind == &CodeActionKind::QUICKFIX)
        }) {
            return json!([]);
        }
        json!(
            self.documents
                .get(&params.text_document.uri)
                .map_or_else(Vec::new, |document| document.code_actions(
                    params.range,
                    self.client.versioned_edits,
                    self.client.related_information
                ))
        )
    }

    /// Formats an open document and returns at most one whole-document edit.
    fn format_document(&self, uri: &Uri) -> serde_json::Result<Value> {
        let Some(document) = self.documents.get(uri) else {
            return Ok(Value::Null);
        };
        let options = workspace::file_path(uri).map_or_else(
            || Ok(compose_format::Options::default()),
            |path| compose_format::options_for_path(self.workspace.files(), &path),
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
            .module_renames(self.workspace.files(), position.position, &params.new_name)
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
    fn rename_files(&mut self, outbox: &mut Outbox, params: &RenameFilesParams) -> Result<()> {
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
                    outbox,
                    PublishDiagnosticsParams::new(document.uri.clone(), vec![], None),
                );
            }
            buffers.push((uri, document.version, document.text.clone()));
        }
        buffers.sort_by(|left, right| left.0.as_str().cmp(right.0.as_str()));
        // Rebuild path identities and disk snapshots after file/folder
        // moves, installing every unsaved buffer before any analysis.
        self.workspace = workspace::Workspace::new(self.workspace.sources.files_handle());
        for (uri, _, text) in &buffers {
            self.workspace.update(uri, text)?;
        }
        self.documents.clear();
        for (uri, version, text) in buffers {
            let document = self
                .workspace
                .document(uri.clone(), version, text, &self.library)?;
            self.publish(outbox, &document);
            self.documents.insert(uri, document);
        }
        Ok(())
    }

    /// Applies one document/workspace lifecycle notification.
    fn notification(&mut self, outbox: &mut Outbox, notification: Notification) -> Result<()> {
        match notification.method.as_str() {
            "workspace/didRenameFiles" => {
                let params = parse(notification.params)?;
                self.rename_files(outbox, &params)?;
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
                self.publish(outbox, &document);
                self.documents.insert(text.uri.clone(), document);
                self.refresh_program_documents(outbox, &text.uri)?;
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
                self.publish(outbox, &document);
                self.documents
                    .insert(params.text_document.uri.clone(), document);
                self.refresh_program_documents(outbox, &params.text_document.uri)?;
            }
            "textDocument/didClose" => {
                let params: DidCloseTextDocumentParams = parse(notification.params)?;
                self.documents.remove(&params.text_document.uri);
                self.workspace.close(&params.text_document.uri)?;
                Self::send_diagnostics(
                    outbox,
                    PublishDiagnosticsParams::new(params.text_document.uri.clone(), vec![], None),
                );
                self.refresh_program_documents(outbox, &params.text_document.uri)?;
            }
            // No work is queued: cancellation and optional client notifications
            // require no state changes in this synchronous implementation.
            _ => {}
        }
        Ok(())
    }

    /// Publishes the current diagnostics for one checked document.
    fn publish(&self, outbox: &mut Outbox, document: &Document) {
        Self::send_diagnostics(
            outbox,
            PublishDiagnosticsParams::new(
                document.uri.clone(),
                document.diagnostics(self.client.related_information),
                Some(document.version),
            ),
        );
    }

    /// Queues a diagnostics notification for the host to send.
    fn send_diagnostics(outbox: &mut Outbox, params: PublishDiagnosticsParams) {
        outbox
            .messages
            .push(Message::Notification(Notification::new(
                "textDocument/publishDiagnostics".into(),
                params,
            )));
    }
}

/// Deserializes typed protocol parameters from a request or notification payload.
fn parse<T: DeserializeOwned>(value: Value) -> serde_json::Result<T> {
    serde_json::from_value(value)
}
