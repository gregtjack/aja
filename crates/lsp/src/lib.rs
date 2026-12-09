//! The Aja language server, which `aja lsp` runs: it talks the Language
//! Server Protocol with an editor over standard input and output.
//!
//! It checks each file the editor has open as the program that starts
//! there (see [`project::entry`] for which directory that is from), with
//! the editor's unsaved text for the files it has open, every time one
//! changes. From that it gives:
//!
//! - diagnostics: every error the module loader, resolver, and type checker
//!   find, with its help and notes;
//! - hover: the type of the expression or binding under the cursor, a
//!   function's signature, or what a type is;
//! - go to definition and find references, for variables, functions,
//!   types, fields, variants, and methods, the standard library's included;
//! - completion of the fields and methods of the value before a `.`, of
//!   what an imported module or a type has after a `::`, and of the
//!   modules and items an `import` can name;
//! - the file's outline.
//!
//! Formatting comes with the formatter (DESIGN.md, roadmap item 8.1).

mod imports;
mod project;
mod symbols;
mod text;

use std::{
    collections::{HashMap, HashSet},
    error::Error,
    path::{Path, PathBuf},
};

use aja_frontend::{
    ast::{Location, Source, Span},
    check::{Info, Member, MemberKind},
    diagnostic::{Diagnostic, Files},
    module::{self, ItemKind},
};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, Response};
use lsp_types::{
    notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, Notification as _,
        PublishDiagnostics,
    },
    request::{
        Completion, DocumentSymbolRequest, GotoDefinition, HoverRequest, References, Request as _,
    },
    CompletionItem, CompletionItemKind, CompletionOptions, CompletionParams, CompletionResponse,
    DiagnosticSeverity, DidChangeTextDocumentParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, DocumentSymbolParams, DocumentSymbolResponse, GotoDefinitionParams,
    GotoDefinitionResponse, Hover, HoverContents, HoverParams, HoverProviderCapability,
    InitializeParams, MarkupContent, MarkupKind, OneOf, Position, PublishDiagnosticsParams,
    ReferenceParams, ServerCapabilities, ServerInfo, TextDocumentSyncCapability,
    TextDocumentSyncKind, Url,
};

pub type Result<T> = std::result::Result<T, Box<dyn Error + Send + Sync>>;

/// Serve an editor over standard input and output until it shuts the
/// server down.
pub fn run() -> Result<()> {
    let (connection, threads) = Connection::stdio();
    serve(connection)?;
    threads.join()?;
    Ok(())
}

/// What the server can do, as it tells the editor.
fn capabilities() -> ServerCapabilities {
    ServerCapabilities {
        text_document_sync: Some(TextDocumentSyncCapability::Kind(TextDocumentSyncKind::FULL)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        definition_provider: Some(OneOf::Left(true)),
        references_provider: Some(OneOf::Left(true)),
        document_symbol_provider: Some(OneOf::Left(true)),
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(vec![".".into(), ":".into(), "{".into()]),
            ..Default::default()
        }),
        ..Default::default()
    }
}

/// Serve the editor at the other end of `connection`, from its
/// `initialize` request until it shuts the server down.
pub fn serve(connection: Connection) -> Result<()> {
    let init = serde_json::json!({
        "capabilities": capabilities(),
        "serverInfo": ServerInfo {
            name: "aja".into(),
            version: Some(env!("CARGO_PKG_VERSION").into()),
        },
    });
    let (id, params) = connection.initialize_start()?;
    connection.initialize_finish(id, init)?;
    let params: InitializeParams = serde_json::from_value(params)?;
    let mut server = Server::new(&params);
    for message in &connection.receiver {
        match message {
            Message::Request(request) => {
                if connection.handle_shutdown(&request)? {
                    return Ok(());
                }
                let response = server.request(request);
                connection.sender.send(Message::Response(response))?;
            }
            Message::Notification(notification) => {
                for out in server.notification(notification) {
                    connection.sender.send(Message::Notification(out))?;
                }
            }
            Message::Response(_) => {}
        }
    }
    Ok(())
}

/// The program that starts at an open file, as last checked.
struct Analyzed {
    files: Files,
    info: Info,
    /// The directory the program's module paths start from.
    root: PathBuf,
    /// Every file of the program on disk, the open one included.
    paths: HashSet<PathBuf>,
    /// The files other than the open one that its diagnostics were last
    /// published for, which must be cleared once they have none.
    published: HashSet<PathBuf>,
}

impl Analyzed {
    /// The text of the open file, as checked.
    fn text(&self) -> &str {
        self.files.text(Source::MAIN)
    }

    /// The editor's location for `span`, which may be in another file of
    /// the program, or in the standard library or the prelude.
    fn location(&self, span: Span) -> Option<lsp_types::Location> {
        let source = span.start.source;
        let (path, text) = match source {
            Source::Prelude => (project::prelude_file()?, aja_frontend::prelude::source()),
            Source::File(_) => {
                let shown = self.files.path(source);
                let path = project::library_file(shown).unwrap_or_else(|| PathBuf::from(shown));
                (path, self.files.text(source))
            }
        };
        let uri = Url::from_file_path(path).ok()?;
        Some(lsp_types::Location::new(uri, text::range(text, span)))
    }
}

struct Server {
    workspace: Vec<PathBuf>,
    /// The text of each file the editor has open.
    open: HashMap<PathBuf, String>,
    analyzed: HashMap<PathBuf, Analyzed>,
}

/// The path of a `file:` URI.
fn path_of(uri: &Url) -> Option<PathBuf> {
    uri.to_file_path().ok()
}

impl Server {
    fn new(params: &InitializeParams) -> Self {
        let mut workspace: Vec<PathBuf> = params
            .workspace_folders
            .iter()
            .flatten()
            .filter_map(|f| path_of(&f.uri))
            .collect();
        #[allow(deprecated)]
        if let Some(root) = params.root_uri.as_ref().and_then(path_of) {
            workspace.push(root);
        }
        Server {
            workspace,
            open: HashMap::new(),
            analyzed: HashMap::new(),
        }
    }

    // ---- Checking ------------------------------------------------------------

    /// Check the program that starts at `path`, whose text is `text`.
    /// Check the program that starts at `path`, whose text is `text`, from
    /// the root this returns.
    fn analyze(&self, path: &Path, text: &str) -> (module::Analysis, PathBuf) {
        let exists = |p: &Path| self.open.contains_key(p) || p.is_file();
        let (root, rel) = project::entry(path, text, &self.workspace, exists);
        let mut open = self.open.clone();
        open.insert(path.to_path_buf(), text.to_string());
        let overlay = project::Overlay {
            root: root.clone(),
            open: &open,
        };
        (module::analyze(&overlay, &rel), root)
    }

    /// Check the program that starts at the open file `path` again, and say
    /// what its diagnostics now are.
    fn refresh(&mut self, path: &Path) -> Vec<Notification> {
        let Some(text) = self.open.get(path) else {
            return Vec::new();
        };
        let (analysis, root) = self.analyze(path, text);
        let mut by_file: HashMap<PathBuf, Vec<lsp_types::Diagnostic>> = HashMap::new();
        by_file.insert(path.to_path_buf(), Vec::new());
        for error in &analysis.errors {
            let (file, range) = diagnostic_place(error, &analysis.files, path);
            by_file.entry(file).or_default().push(to_lsp(error, range));
        }
        let paths: HashSet<PathBuf> = analysis
            .files
            .iter()
            .map(|(p, _)| PathBuf::from(p))
            .filter(|p| p.is_absolute())
            .collect();
        let before = self
            .analyzed
            .remove(path)
            .map_or_else(HashSet::new, |a| a.published);
        // An open file's diagnostics are those of the program that starts
        // there; another's, which only this program has, are published
        // with this one's.
        let mut published = HashSet::new();
        let mut out = Vec::new();
        for (file, diagnostics) in by_file {
            if file != path {
                if self.open.contains_key(&file) {
                    continue;
                }
                published.insert(file.clone());
            }
            out.extend(publish(&file, diagnostics));
        }
        for stale in before.difference(&published) {
            if !self.open.contains_key(stale) {
                out.extend(publish(stale, Vec::new()));
            }
        }
        self.analyzed.insert(
            path.to_path_buf(),
            Analyzed {
                files: analysis.files,
                info: analysis.info,
                root,
                paths,
                published,
            },
        );
        out
    }

    /// Check again `path` and every open file whose program includes it.
    fn changed(&mut self, path: &Path) -> Vec<Notification> {
        let mut out = self.refresh(path);
        let dependents: Vec<PathBuf> = self
            .analyzed
            .iter()
            .filter(|(p, a)| p.as_path() != path && a.paths.contains(path))
            .map(|(p, _)| p.clone())
            .collect();
        for p in dependents {
            out.extend(self.refresh(&p));
        }
        out
    }

    // ---- Notifications -------------------------------------------------------

    fn notification(&mut self, n: Notification) -> Vec<Notification> {
        match n.method.as_str() {
            DidOpenTextDocument::METHOD => {
                let Ok(p) = serde_json::from_value::<DidOpenTextDocumentParams>(n.params) else {
                    return Vec::new();
                };
                let Some(path) = path_of(&p.text_document.uri) else {
                    return Vec::new();
                };
                self.open.insert(path.clone(), p.text_document.text);
                self.changed(&path)
            }
            DidChangeTextDocument::METHOD => {
                let Ok(p) = serde_json::from_value::<DidChangeTextDocumentParams>(n.params) else {
                    return Vec::new();
                };
                let Some(path) = path_of(&p.text_document.uri) else {
                    return Vec::new();
                };
                // The server asks for the whole text on every change.
                let Some(change) = p.content_changes.into_iter().last() else {
                    return Vec::new();
                };
                self.open.insert(path.clone(), change.text);
                self.changed(&path)
            }
            DidCloseTextDocument::METHOD => {
                let Ok(p) = serde_json::from_value::<DidCloseTextDocumentParams>(n.params) else {
                    return Vec::new();
                };
                let Some(path) = path_of(&p.text_document.uri) else {
                    return Vec::new();
                };
                self.open.remove(&path);
                let mut out = publish(&path, Vec::new());
                if let Some(a) = self.analyzed.remove(&path) {
                    for file in a.published.iter().filter(|f| !self.open.contains_key(*f)) {
                        out.extend(publish(file, Vec::new()));
                    }
                }
                // Programs that import it now read it from disk.
                let dependents: Vec<PathBuf> = self
                    .analyzed
                    .iter()
                    .filter(|(_, a)| a.paths.contains(&path))
                    .map(|(p, _)| p.clone())
                    .collect();
                for p in dependents {
                    out.extend(self.refresh(&p));
                }
                out
            }
            _ => Vec::new(),
        }
    }

    // ---- Requests ------------------------------------------------------------

    fn request(&mut self, r: Request) -> Response {
        let id = r.id.clone();
        let result = match r.method.as_str() {
            HoverRequest::METHOD => self.handle(r, Self::hover),
            GotoDefinition::METHOD => self.handle(r, Self::definition),
            References::METHOD => self.handle(r, Self::references),
            Completion::METHOD => self.handle(r, Self::completion),
            DocumentSymbolRequest::METHOD => self.handle(r, Self::symbols),
            _ => {
                return Response::new_err(
                    id,
                    ErrorCode::MethodNotFound as i32,
                    format!("unsupported request: {}", r.method),
                )
            }
        };
        match result {
            Ok(value) => Response::new_ok(id, value),
            Err(message) => Response::new_err(id, ErrorCode::InvalidParams as i32, message),
        }
    }

    /// Answer `r` with `f`, given its parameters.
    fn handle<P, R>(
        &mut self,
        r: Request,
        f: impl FnOnce(&mut Self, P) -> R,
    ) -> std::result::Result<serde_json::Value, String>
    where
        P: serde::de::DeserializeOwned,
        R: serde::Serialize,
    {
        let params: P = serde_json::from_value(r.params).map_err(|e| e.to_string())?;
        serde_json::to_value(f(self, params)).map_err(|e| e.to_string())
    }

    /// The checked program that starts at `uri`, and the front end's
    /// location for `pos` in it.
    fn at(&self, uri: &Url, pos: Position) -> Option<(&Analyzed, Location)> {
        let analyzed = self.analyzed.get(&path_of(uri)?)?;
        let at = text::location(analyzed.text(), pos, Source::MAIN);
        Some((analyzed, at))
    }

    fn hover(&mut self, p: HoverParams) -> Option<Hover> {
        let doc = p.text_document_position_params;
        let (analyzed, at) = self.at(&doc.text_document.uri, doc.position)?;
        let (span, shown) = analyzed.info.hover(at)?;
        Some(Hover {
            contents: HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: format!("```aja\n{shown}\n```"),
            }),
            range: Some(text::range(analyzed.text(), span)),
        })
    }

    fn definition(&mut self, p: GotoDefinitionParams) -> Option<GotoDefinitionResponse> {
        let doc = p.text_document_position_params;
        let (analyzed, at) = self.at(&doc.text_document.uri, doc.position)?;
        let def = analyzed.info.definition(at)?;
        Some(GotoDefinitionResponse::Scalar(analyzed.location(def)?))
    }

    fn references(&mut self, p: ReferenceParams) -> Option<Vec<lsp_types::Location>> {
        let doc = p.text_document_position;
        let (analyzed, at) = self.at(&doc.text_document.uri, doc.position)?;
        let mut refs = analyzed.info.references(at);
        if !p.context.include_declaration {
            if let Some(def) = analyzed.info.definition(at) {
                refs.retain(|s| *s != def);
            }
        }
        Some(
            refs.into_iter()
                .filter_map(|s| analyzed.location(s))
                .collect(),
        )
    }

    fn symbols(&mut self, p: DocumentSymbolParams) -> Option<DocumentSymbolResponse> {
        let text = self.open.get(&path_of(&p.text_document.uri)?)?;
        Some(DocumentSymbolResponse::Nested(symbols::outline(text)))
    }

    /// What can follow the cursor where something is being named:
    ///
    /// - after a `.`, the fields and methods of the value before it;
    /// - after `name::`, the `pub` functions and types of the module
    ///   imported as `name`, or else the variants and associated functions
    ///   of the type `name` (and after `a::b::`, of the type `a::b`);
    /// - in an `import`, the modules and items it can name (see
    ///   [`imports`]).
    ///
    /// Code being typed after a `.` or `::` is rarely a program yet (`p.`
    /// has no name after it, and `p.na` is missing its `;`), so the file is
    /// checked with a name written in at the cursor, and then with a `;`
    /// after it too, until what comes before is known.
    fn completion(&mut self, p: CompletionParams) -> Option<CompletionResponse> {
        let doc = p.text_document_position;
        let path = path_of(&doc.text_document.uri)?;
        let text = self.open.get(&path)?.clone();
        let offset = text::offset(&text, doc.position);
        let line_start = text[..offset].rfind('\n').map_or(0, |i| i + 1);
        if let Some(context) = imports::context(&text[line_start..offset]) {
            let root = match self.analyzed.get(&path) {
                Some(a) => a.root.clone(),
                None => {
                    let exists = |p: &Path| self.open.contains_key(p) || p.is_file();
                    project::entry(&path, &text, &self.workspace, exists).0
                }
            };
            let items = imports::completions(&context, &root, &path, &self.open);
            return Some(CompletionResponse::Array(items));
        }
        let is_name = |c: char| c.is_alphanumeric() || c == '_';
        let word_start = text[..offset].rfind(|c| !is_name(c)).map_or(0, |i| i + 1);
        let before = text[..word_start].trim_end();
        let after = if before.ends_with('.') {
            After::Dot
        } else {
            let head = before.strip_suffix("::")?.trim_end();
            let name_start = head.rfind(|c| !is_name(c)).map_or(0, |i| i + 1);
            if name_start == head.len() {
                return None;
            }
            // Only a name by itself can be a module imported whole;
            // `a::b::` is always a type's path.
            let alias = (!head[..name_start].ends_with("::")).then(|| head[name_start..].into());
            After::Path(alias)
        };
        let name = if word_start == offset { "complete" } else { "" };
        let at = text::location(&text, doc.position, Source::MAIN);
        for end in ["", ";"] {
            let edited = format!("{}{name}{end}{}", &text[..offset], &text[offset..]);
            let (analysis, _) = self.analyze(&path, &edited);
            let items = match &after {
                After::Dot => completions(&analysis.info, at),
                After::Path(alias) => alias
                    .as_deref()
                    .and_then(|alias| module_completions(&analysis, alias))
                    .or_else(|| analysis.info.type_members(at).map(member_items)),
            };
            if let Some(items) = items {
                return Some(CompletionResponse::Array(items));
            }
        }
        None
    }
}

/// What a completion follows.
enum After {
    /// A `.`, after a value.
    Dot,
    /// A `::`, after a path, which may be a single name.
    Path(Option<String>),
}

/// The `pub` items of the module imported as `alias`, if the file imports
/// one whole by that name.
fn module_completions(analysis: &module::Analysis, alias: &str) -> Option<Vec<CompletionItem>> {
    let items = analysis.imports.get(alias)?;
    Some(
        items
            .iter()
            .map(|item| CompletionItem {
                label: item.name.to_string(),
                kind: Some(match item.kind {
                    ItemKind::Function => CompletionItemKind::FUNCTION,
                    ItemKind::Const => CompletionItemKind::CONSTANT,
                    ItemKind::Struct => CompletionItemKind::STRUCT,
                    ItemKind::Enum => CompletionItemKind::ENUM,
                    ItemKind::Trait => CompletionItemKind::INTERFACE,
                }),
                detail: analysis.info.signature(&item.global).map(String::from),
                ..Default::default()
            })
            .collect(),
    )
}

/// What can follow the `.` before `at`, if `info` knows the value's type.
fn completions(info: &Info, at: Location) -> Option<Vec<CompletionItem>> {
    if let Some(items) = info.tuple_members(at) {
        return Some(
            items
                .into_iter()
                .map(|(i, t)| CompletionItem {
                    label: i.to_string(),
                    kind: Some(CompletionItemKind::FIELD),
                    detail: Some(t.to_string()),
                    ..Default::default()
                })
                .collect(),
        );
    }
    info.members(at).map(member_items)
}

/// Completions for fields, methods, variants, or associated functions.
fn member_items(members: Vec<&Member>) -> Vec<CompletionItem> {
    members
        .into_iter()
        .map(|m| CompletionItem {
            label: m.name.to_string(),
            kind: Some(match m.kind {
                MemberKind::Field => CompletionItemKind::FIELD,
                MemberKind::Method => CompletionItemKind::METHOD,
                MemberKind::Variant => CompletionItemKind::ENUM_MEMBER,
                MemberKind::Function => CompletionItemKind::FUNCTION,
            }),
            detail: Some(m.detail.clone()),
            ..Default::default()
        })
        .collect()
}

/// Which file `error`, found checking the program that starts at `main`,
/// is shown in, and where. One with no place, or in the standard library
/// (which can only be a bug), is shown at the start of `main`.
fn diagnostic_place(error: &Diagnostic, files: &Files, main: &Path) -> (PathBuf, lsp_types::Range) {
    let start = lsp_types::Range::default();
    let Some((from, to)) = error.span else {
        return (main.to_path_buf(), start);
    };
    let path = match from.source {
        Source::Prelude => return (main.to_path_buf(), start),
        source => PathBuf::from(files.path(source)),
    };
    if !path.is_absolute() {
        return (main.to_path_buf(), start);
    }
    let range = text::range(files.text(from.source), Span::new(from, to));
    (path, range)
}

fn to_lsp(error: &Diagnostic, range: lsp_types::Range) -> lsp_types::Diagnostic {
    let mut message = error.message.clone();
    for note in &error.notes {
        message += &format!("\nnote: {note}");
    }
    if let Some(help) = &error.help {
        message += &format!("\nhelp: {help}");
    }
    lsp_types::Diagnostic {
        range,
        severity: Some(DiagnosticSeverity::ERROR),
        source: Some("aja".into()),
        message,
        ..Default::default()
    }
}

/// The notification that `file`'s diagnostics are now `diagnostics`.
fn publish(file: &Path, diagnostics: Vec<lsp_types::Diagnostic>) -> Vec<Notification> {
    let Ok(uri) = Url::from_file_path(file) else {
        return Vec::new();
    };
    let params = PublishDiagnosticsParams {
        uri,
        diagnostics,
        version: None,
    };
    vec![Notification::new(PublishDiagnostics::METHOD.into(), params)]
}
