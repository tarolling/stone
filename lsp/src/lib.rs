//! A language server for stone.
//!
//! [`run`] speaks the Language Server Protocol over a [`Connection`]. Each open document is
//! analyzed as part of the program it belongs to (see [`Document::in_program`]) whenever any open
//! document changes, which publishes its diagnostics, and requests like hover and rename are
//! answered from that analysis by [`features`].

use std::collections::{HashMap, HashSet};
use std::error::Error;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

use lsp_server::{Connection, ErrorCode, ExtractError, Message, Notification, Request, Response};
use lsp_types::notification::{
    DidChangeConfiguration, DidChangeTextDocument, DidChangeWatchedFiles, DidCloseTextDocument,
    DidOpenTextDocument, Notification as LspNotification, PublishDiagnostics,
};
use lsp_types::request::{
    CodeActionRequest, Completion, DocumentSymbolRequest, Formatting, GotoDefinition, HoverRequest,
    InlayHintRefreshRequest, InlayHintRequest, PrepareRenameRequest, References,
    RegisterCapability, Rename, Request as LspRequest, SignatureHelpRequest,
};
use lsp_types::{
    CodeActionProviderCapability, CompletionOptions, CompletionResponse, Diagnostic,
    DidChangeWatchedFilesRegistrationOptions, DocumentSymbolResponse, FileSystemWatcher,
    GlobPattern, GotoDefinitionResponse, HoverProviderCapability, InitializeParams,
    InitializeResult, OneOf, PositionEncodingKind, PublishDiagnosticsParams, Registration,
    RegistrationParams, RenameOptions, ServerCapabilities, ServerInfo, SignatureHelpOptions,
    TextDocumentSyncCapability, TextDocumentSyncKind, Uri, WorkDoneProgressOptions,
};

use stone::project::{FsSources, Sources};

use crate::features::{Builtins, Document, HintOptions};
use crate::line_index::Encoding;
use crate::uri::{file_path, file_uri};

pub mod features;
pub mod line_index;
pub mod mcp;
pub mod uri;

/// Runs the server until the client shuts it down.
///
/// The server prefers UTF-8 positions, which match stone's own columns more closely, and falls back
/// to UTF-16, the protocol's default, for clients that do not offer UTF-8.
pub fn run(connection: Connection) -> Result<(), Box<dyn Error + Send + Sync>> {
    let (id, params) = connection.initialize_start()?;
    let params: InitializeParams = serde_json::from_value(params)?;
    let encoding = negotiate_encoding(&params);
    let result = InitializeResult {
        capabilities: capabilities(encoding),
        server_info: Some(ServerInfo {
            name: "stone-lsp".to_string(),
            version: Some(env!("CARGO_PKG_VERSION").to_string()),
        }),
    };
    connection.initialize_finish(id, serde_json::to_value(result)?)?;
    if watches_files(&params) {
        connection.sender.send(watch_packages()?.into())?;
    }

    let refreshes_hints = params
        .capabilities
        .workspace
        .as_ref()
        .and_then(|workspace| workspace.inlay_hint.as_ref())
        .and_then(|hints| hints.refresh_support)
        == Some(true);
    let settings = params.initialization_options.as_ref();
    let hints = match settings.and_then(|options| options.get("inlayHints")) {
        Some(hints) => HintOptions::default().updated(hints),
        None => HintOptions::default(),
    };
    let mut refreshes = 0;
    let mut server = Server {
        encoding,
        hints,
        texts: HashMap::new(),
        documents: HashMap::new(),
        published: HashSet::new(),
        builtins: write_builtins_reference().map(Builtins::new),
    };
    for message in &connection.receiver {
        match message {
            Message::Request(request) => {
                if connection.handle_shutdown(&request)? {
                    return Ok(());
                }
                connection
                    .sender
                    .send(server.handle_request(request).into())?;
            }
            Message::Notification(notification)
                if notification.method == DidChangeConfiguration::METHOD =>
            {
                // the inlay hints the editor shows may change, so it is asked to ask again
                if server.configure(notification) && refreshes_hints {
                    refreshes += 1;
                    let refresh = Request::new(
                        format!("stone-hints-{refreshes}").into(),
                        InlayHintRefreshRequest::METHOD.to_string(),
                        (),
                    );
                    connection.sender.send(refresh.into())?;
                }
            }
            Message::Notification(notification) => {
                for reply in server.handle_notification(notification) {
                    connection.sender.send(reply.into())?;
                }
            }
            Message::Response(_) => {}
        }
    }
    Ok(())
}

/// Writes the builtins reference and, beside it, the prelude to a directory for this version of
/// the server, returning the reference's URI, so that going to the definition of a builtin like
/// `print`, or of `some` or `option`, has a file to open.
///
/// For example, on Linux this writes `/tmp/stone-lsp-0.1.0/builtins.stn` and
/// `/tmp/stone-lsp-0.1.0/prelude.stn`.
pub(crate) fn write_builtins_reference() -> Option<Uri> {
    let dir = std::env::temp_dir().join(format!("stone-lsp-{}", env!("CARGO_PKG_VERSION")));
    std::fs::create_dir_all(&dir).ok()?;
    replace_file(&dir.join("prelude.stn"), stone::stdlib::PRELUDE)?;
    let modules = stone::stdlib::SOURCE_MODULES.iter();
    for (module, source) in modules.chain(&stone::stdlib::INTERNAL_SOURCE_MODULES) {
        replace_file(&dir.join(format!("{module}.stn")), source)?;
    }
    let path = dir.join("builtins.stn");
    replace_file(&path, &stone::stdlib::builtins_reference())?;
    file_uri(&path)
}

/// Writes `text` to `path` whole, through a temporary file, since several servers can start at
/// once.
fn replace_file(path: &Path, text: &str) -> Option<()> {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let unique = NEXT.fetch_add(1, Ordering::Relaxed);
    let name = path.file_name()?.to_string_lossy();
    let temporary = path.with_file_name(format!("{name}.{}.{unique}.tmp", std::process::id()));
    std::fs::write(&temporary, text).ok()?;
    std::fs::rename(&temporary, path).ok()
}

/// Returns whether the client can be asked to say when files change on disk.
fn watches_files(params: &InitializeParams) -> bool {
    let watched = params
        .capabilities
        .workspace
        .as_ref()
        .and_then(|workspace| workspace.did_change_watched_files.as_ref());
    watched.and_then(|w| w.dynamic_registration) == Some(true)
}

/// Returns the request that asks the client to say when a `stone.toml` or `stone.lock` changes,
/// as an edit to a manifest or `stone fetch` does, since either can change what is wrong in any
/// program and neither is a document the server is sent.
fn watch_packages() -> Result<Request, serde_json::Error> {
    let watcher = |pattern: &str| FileSystemWatcher {
        glob_pattern: GlobPattern::String(pattern.to_string()),
        kind: None,
    };
    let options = DidChangeWatchedFilesRegistrationOptions {
        watchers: vec![watcher("**/stone.toml"), watcher("**/stone.lock")],
    };
    let params = RegistrationParams {
        registrations: vec![Registration {
            id: "stone-packages".to_string(),
            method: DidChangeWatchedFiles::METHOD.to_string(),
            register_options: Some(serde_json::to_value(options)?),
        }],
    };
    Ok(Request::new(
        "stone-packages".to_string().into(),
        RegisterCapability::METHOD.to_string(),
        params,
    ))
}

/// Picks UTF-8 positions if the client supports them, and UTF-16 otherwise.
fn negotiate_encoding(params: &InitializeParams) -> Encoding {
    let offered = params
        .capabilities
        .general
        .as_ref()
        .and_then(|general| general.position_encodings.as_ref());
    match offered {
        Some(encodings) if encodings.contains(&PositionEncodingKind::UTF8) => Encoding::Utf8,
        _ => Encoding::Utf16,
    }
}

fn capabilities(encoding: Encoding) -> ServerCapabilities {
    ServerCapabilities {
        position_encoding: Some(match encoding {
            Encoding::Utf8 => PositionEncodingKind::UTF8,
            Encoding::Utf16 => PositionEncodingKind::UTF16,
        }),
        // documents are small, so the whole text on every change is simplest
        text_document_sync: Some(TextDocumentSyncCapability::Kind(TextDocumentSyncKind::FULL)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        definition_provider: Some(OneOf::Left(true)),
        references_provider: Some(OneOf::Left(true)),
        rename_provider: Some(OneOf::Right(RenameOptions {
            prepare_provider: Some(true),
            work_done_progress_options: WorkDoneProgressOptions::default(),
        })),
        document_symbol_provider: Some(OneOf::Left(true)),
        document_formatting_provider: Some(OneOf::Left(true)),
        inlay_hint_provider: Some(OneOf::Left(true)),
        // a call's signature shows as its arguments are typed
        signature_help_provider: Some(SignatureHelpOptions {
            trigger_characters: Some(vec!["(".to_string(), ",".to_string()]),
            retrigger_characters: Some(vec![")".to_string()]),
            work_done_progress_options: WorkDoneProgressOptions::default(),
        }),
        // the fixes errors suggest as code
        code_action_provider: Some(CodeActionProviderCapability::Simple(true)),
        // a `.` asks for completion, so a value's fields and methods show as it is typed
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(vec![".".to_string()]),
            ..CompletionOptions::default()
        }),
        ..ServerCapabilities::default()
    }
}

/// The server's state: the documents the client has open.
struct Server {
    encoding: Encoding,
    /// Which kinds of inlay hints the editor's settings ask for.
    hints: HintOptions,
    /// The text of each open document, which wins over what is on disk.
    texts: HashMap<Uri, String>,
    /// The analysis of each open document.
    documents: HashMap<Uri, Document>,
    /// The `stone.toml` and `stone.lock` files whose diagnostics were published last, which are
    /// cleared once no open document's program has them.
    published: HashSet<Uri>,
    /// Where definitions of builtins go, or `None` if the reference file could not be written.
    builtins: Option<Builtins>,
}

impl Server {
    /// Answers a request, with `null` for a document that is not open.
    fn handle_request(&self, request: Request) -> Response {
        match request.method.as_str() {
            HoverRequest::METHOD => self.answer::<HoverRequest>(request, |doc, params| {
                let position = params.text_document_position_params.position;
                Ok(features::hover(doc, position))
            }),
            GotoDefinition::METHOD => self.answer::<GotoDefinition>(request, |doc, params| {
                let at = params.text_document_position_params;
                let location = features::definition(
                    doc,
                    &at.text_document.uri,
                    at.position,
                    self.builtins.as_ref(),
                );
                Ok(location.map(GotoDefinitionResponse::Scalar))
            }),
            References::METHOD => self.answer::<References>(request, |doc, params| {
                let at = params.text_document_position;
                let include = params.context.include_declaration;
                Ok(Some(features::references(
                    doc,
                    &at.text_document.uri,
                    at.position,
                    include,
                )))
            }),
            PrepareRenameRequest::METHOD => self
                .answer::<PrepareRenameRequest>(request, |doc, params| {
                    Ok(features::prepare_rename(doc, params.position))
                }),
            Rename::METHOD => self.answer::<Rename>(request, |doc, params| {
                let at = params.text_document_position;
                features::rename(doc, &at.text_document.uri, at.position, &params.new_name)
                    .map(Some)
            }),
            DocumentSymbolRequest::METHOD => {
                self.answer::<DocumentSymbolRequest>(request, |doc, _| {
                    Ok(Some(DocumentSymbolResponse::Nested(
                        features::document_symbols(doc),
                    )))
                })
            }
            Formatting::METHOD => {
                self.answer::<Formatting>(request, |doc, _| Ok(features::formatting(doc)))
            }
            CodeActionRequest::METHOD => self
                .answer::<CodeActionRequest>(request, |doc, params| {
                    Ok(Some(features::code_actions(doc, params.range)))
                }),
            InlayHintRequest::METHOD => self.answer::<InlayHintRequest>(request, |doc, params| {
                Ok(Some(features::inlay_hints(doc, params.range, &self.hints)))
            }),
            SignatureHelpRequest::METHOD => {
                self.answer::<SignatureHelpRequest>(request, |doc, params| {
                    let position = params.text_document_position_params.position;
                    Ok(features::signature_help(doc, position, &self.workspace()))
                })
            }
            Completion::METHOD => self.answer::<Completion>(request, |doc, params| {
                let position = params.text_document_position.position;
                Ok(Some(CompletionResponse::Array(features::completion(
                    doc,
                    position,
                    &self.workspace(),
                ))))
            }),
            method => Response::new_err(
                request.id.clone(),
                ErrorCode::MethodNotFound as i32,
                format!("unknown request '{method}'"),
            ),
        }
    }

    /// Decodes the parameters of request `R`, finds its document, and encodes `answer`'s result,
    /// or its error message as a failed request.
    fn answer<R>(
        &self,
        request: Request,
        answer: impl FnOnce(&Document, R::Params) -> Result<R::Result, String>,
    ) -> Response
    where
        R: LspRequest,
        R::Params: DocumentParams,
        R::Result: Default,
    {
        let id = request.id.clone();
        let params = match request.extract::<R::Params>(R::METHOD) {
            Ok((_, params)) => params,
            Err(ExtractError::JsonError { error, .. }) => {
                return Response::new_err(id, ErrorCode::InvalidParams as i32, error.to_string());
            }
            Err(ExtractError::MethodMismatch(request)) => {
                unreachable!("dispatched {} as {}", request.method, R::METHOD)
            }
        };
        let Some(doc) = self.documents.get(params.uri()) else {
            return Response::new_ok(id, R::Result::default());
        };
        match answer(doc, params) {
            Ok(result) => Response::new_ok(id, result),
            Err(message) => Response::new_err(id, ErrorCode::RequestFailed as i32, message),
        }
    }

    /// Updates the open documents, returning the diagnostics to publish for any that changed.
    /// Takes the settings a `workspace/didChangeConfiguration` notification sends, under
    /// `stone`, returning whether the inlay hints to show changed.
    fn configure(&mut self, notification: Notification) -> bool {
        let Ok(params) = notification
            .extract::<<DidChangeConfiguration as LspNotification>::Params>(
                DidChangeConfiguration::METHOD,
            )
        else {
            return false;
        };
        let Some(hints) = params.settings.pointer("/stone/inlayHints") else {
            return false;
        };
        let old = self.hints;
        self.hints = old.updated(hints);
        self.hints != old
    }

    fn handle_notification(&mut self, notification: Notification) -> Vec<Notification> {
        let (uri, text) = match notification.method.as_str() {
            DidOpenTextDocument::METHOD => {
                let Ok(params) = notification
                    .extract::<<DidOpenTextDocument as LspNotification>::Params>(
                        DidOpenTextDocument::METHOD,
                    )
                else {
                    return vec![];
                };
                (params.text_document.uri, Some(params.text_document.text))
            }
            DidChangeTextDocument::METHOD => {
                let Ok(mut params) = notification
                    .extract::<<DidChangeTextDocument as LspNotification>::Params>(
                        DidChangeTextDocument::METHOD,
                    )
                else {
                    return vec![];
                };
                // with full sync, the last change holds the whole text
                let Some(change) = params.content_changes.pop() else {
                    return vec![];
                };
                (params.text_document.uri, Some(change.text))
            }
            DidCloseTextDocument::METHOD => {
                let Ok(params) = notification
                    .extract::<<DidCloseTextDocument as LspNotification>::Params>(
                        DidCloseTextDocument::METHOD,
                    )
                else {
                    return vec![];
                };
                (params.text_document.uri, None)
            }
            // a manifest or lockfile changed on disk
            DidChangeWatchedFiles::METHOD => return self.reanalyze(None),
            _ => return vec![],
        };

        match text {
            Some(text) => {
                self.texts.insert(uri.clone(), text);
            }
            None => {
                self.texts.remove(&uri);
                self.documents.remove(&uri);
            }
        }
        self.reanalyze(Some(uri))
    }

    /// Analyzes every open document again, returning the diagnostics to publish: those of
    /// `changed` first, which may have been closed, then the other documents', then those of
    /// the packages' files.
    fn reanalyze(&mut self, changed: Option<Uri>) -> Vec<Notification> {
        // a change to one file can change what is wrong in any other file of its program
        let workspace = self.workspace();
        self.documents = self
            .texts
            .iter()
            .map(|(uri, text)| {
                let path = file_path(uri);
                // the prelude and modules the server wrote out are stone's, not a program's
                let builtin = path
                    .as_deref()
                    .zip(self.builtins.as_ref())
                    .and_then(|(path, builtins)| builtins.written(path))
                    .and_then(|written| Document::builtin(written, text, self.encoding));
                let doc = builtin
                    .or_else(|| {
                        path.and_then(|path| Document::in_program(&path, &workspace, self.encoding))
                    })
                    .unwrap_or_else(|| Document::new(text.clone(), self.encoding));
                (uri.clone(), doc)
            })
            .collect();

        // the changed document first, and a closed one's diagnostics are cleared
        let mut uris: Vec<&Uri> = self
            .documents
            .keys()
            .filter(|u| Some(*u) != changed.as_ref())
            .collect();
        uris.sort_by_key(|u| u.as_str());
        let mut replies: Vec<Notification> = changed
            .iter()
            .map(|uri| publish(uri, self.documents.get(uri)))
            .collect();
        replies.extend(uris.into_iter().map(|u| publish(u, self.documents.get(u))));

        // a package file may belong to several programs, which find the same errors in it
        let mut packages: Vec<(Uri, Vec<Diagnostic>)> = vec![];
        for doc in self.documents.values() {
            for (uri, found) in features::package_diagnostics(doc) {
                let at = match packages.iter().position(|(u, _)| *u == uri) {
                    Some(at) => at,
                    None => {
                        packages.push((uri, vec![]));
                        packages.len() - 1
                    }
                };
                for diagnostic in found {
                    if !packages[at].1.contains(&diagnostic) {
                        packages[at].1.push(diagnostic);
                    }
                }
            }
        }
        packages.sort_by_key(|(u, _)| u.as_str().to_string());
        let mut cleared: Vec<Uri> = self
            .published
            .iter()
            .filter(|uri| !packages.iter().any(|(u, _)| u == *uri))
            .cloned()
            .collect();
        cleared.sort_by_key(|u| u.as_str().to_string());
        self.published = packages.iter().map(|(uri, _)| uri.clone()).collect();
        for (uri, found) in packages {
            let params = PublishDiagnosticsParams::new(uri, found, None);
            replies.push(Notification::new(
                PublishDiagnostics::METHOD.to_string(),
                params,
            ));
        }
        replies.extend(cleared.iter().map(|uri| publish(uri, None)));
        replies
    }

    /// Returns the files of the workspace, with the open documents' text over what is on disk.
    fn workspace(&self) -> Workspace {
        Workspace {
            open: self
                .texts
                .iter()
                .filter_map(|(uri, text)| Some((file_path(uri)?, text.clone())))
                .collect(),
        }
    }
}

/// Returns the notification that publishes a document's diagnostics, or clears them if it is
/// closed.
fn publish(uri: &Uri, doc: Option<&Document>) -> Notification {
    let diagnostics = doc.map(features::diagnostics).unwrap_or_default();
    let params = PublishDiagnosticsParams::new(uri.clone(), diagnostics, None);
    Notification::new(PublishDiagnostics::METHOD.to_string(), params)
}

/// The files programs are read from: the open documents, then the filesystem.
struct Workspace {
    open: HashMap<PathBuf, String>,
}

impl Sources for Workspace {
    fn read(&self, path: &Path) -> Option<String> {
        self.open
            .get(path)
            .cloned()
            .or_else(|| FsSources.read(path))
    }

    fn is_dir(&self, path: &Path) -> bool {
        FsSources.is_dir(path) || self.open.keys().any(|p| p != path && p.starts_with(path))
    }

    fn entries(&self, dir: &Path) -> Vec<PathBuf> {
        let mut entries = FsSources.entries(dir);
        entries.extend(
            self.open
                .keys()
                .filter_map(|p| p.strip_prefix(dir).ok()?.components().next())
                .map(|first| dir.join(first)),
        );
        entries.sort();
        entries.dedup();
        entries
    }
}

/// Request parameters that name the document they are about.
trait DocumentParams {
    fn uri(&self) -> &Uri;
}

impl DocumentParams for lsp_types::CodeActionParams {
    fn uri(&self) -> &Uri {
        &self.text_document.uri
    }
}

impl DocumentParams for lsp_types::SignatureHelpParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position_params.text_document.uri
    }
}

impl DocumentParams for lsp_types::InlayHintParams {
    fn uri(&self) -> &Uri {
        &self.text_document.uri
    }
}

impl DocumentParams for lsp_types::HoverParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position_params.text_document.uri
    }
}

impl DocumentParams for lsp_types::GotoDefinitionParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position_params.text_document.uri
    }
}

impl DocumentParams for lsp_types::ReferenceParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position.text_document.uri
    }
}

impl DocumentParams for lsp_types::TextDocumentPositionParams {
    fn uri(&self) -> &Uri {
        &self.text_document.uri
    }
}

impl DocumentParams for lsp_types::DocumentFormattingParams {
    fn uri(&self) -> &Uri {
        &self.text_document.uri
    }
}

impl DocumentParams for lsp_types::RenameParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position.text_document.uri
    }
}

impl DocumentParams for lsp_types::DocumentSymbolParams {
    fn uri(&self) -> &Uri {
        &self.text_document.uri
    }
}

impl DocumentParams for lsp_types::CompletionParams {
    fn uri(&self) -> &Uri {
        &self.text_document_position.text_document.uri
    }
}
