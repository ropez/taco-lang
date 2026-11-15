use crate::{error::ParseErrorKind, lexer::Loc, parser::Parser, setup, validate::Validator};
use lsp_server::{Connection, Message, Request, Response, ResponseError};
use lsp_types::{
    ClientCapabilities, Diagnostic, DiagnosticOptions, DiagnosticServerCapabilities,
    DidChangeTextDocumentParams, DidOpenTextDocumentParams, DocumentDiagnosticParams,
    DocumentDiagnosticReport, FullDocumentDiagnosticReport, GotoDefinitionParams,
    GotoDefinitionResponse, Hover, HoverContents, HoverParams, HoverProviderCapability,
    InitializeParams, InitializeResult, Location, MarkedString, OneOf, Position, Range,
    RelatedFullDocumentDiagnosticReport, RelatedUnchangedDocumentDiagnosticReport,
    ServerCapabilities, ServerInfo, TextDocumentPositionParams, TextDocumentSyncCapability,
    TextDocumentSyncKind, TypeDefinitionProviderCapability, UnchangedDocumentDiagnosticReport, Uri,
};
use serde_json::Value;
use std::{collections::HashMap, error::Error, fmt, io::stderr, sync::RwLock};

use crate::inspector::{Inspector, Reference};

pub fn server_main() -> Result<(), Box<dyn Error>> {
    let (connection, io_threads) = Connection::stdio();

    // Run the server
    let (id, params) = connection.initialize_start()?;

    let init_params: InitializeParams = serde_json::from_value(params).unwrap();
    let _client_capabilities: ClientCapabilities = init_params.capabilities;

    let initialize_data = serde_json::to_value(InitializeResult {
        capabilities: ServerCapabilities {
            text_document_sync: Some(TextDocumentSyncCapability::Kind(TextDocumentSyncKind::FULL)),
            type_definition_provider: Some(TypeDefinitionProviderCapability::Simple(true)),
            definition_provider: Some(OneOf::Left(true)),
            diagnostic_provider: Some(DiagnosticServerCapabilities::Options(
                DiagnosticOptions::default(),
            )),
            hover_provider: Some(HoverProviderCapability::Simple(true)),

            ..ServerCapabilities::default()
        },
        server_info: Some(ServerInfo {
            name: "taco-server".to_string(),
            version: Some("0.1".to_string()),
        }),
    })?;

    connection.initialize_finish(id, initialize_data)?;

    let state = RwLock::new(HashMap::new());

    eprintln!("Server running");

    for msg in &connection.receiver {
        match msg {
            Message::Request(req) => {
                if connection.handle_shutdown(&req)? {
                    break;
                }

                if let Err(err) = handle_request_wrapper(&state, &connection, req) {
                    eprint!("Error in handle_request_wrapper: {}", err);
                }
            }

            Message::Response(_) => {}

            Message::Notification(notification) => {
                if let Err(err) = handle_notification(&state, notification) {
                    eprint!("Error in handle_notification: {}", err);
                }
            }
        }
    }

    io_threads.join()?;

    Ok(())
}

#[derive(Clone, Debug, Default)]
struct DocumentContext {
    text: String,
}

impl DocumentContext {
    fn create(text: String) -> Self {
        Self { text }
    }
}

fn handle_notification(
    state: &RwLock<HashMap<Uri, DocumentContext>>,
    notification: lsp_server::Notification,
) -> Result<(), Box<dyn Error>> {
    // eprintln!("notification: {}", notification.method);

    match notification.method.as_str() {
        "textDocument/didOpen" => {
            let open_params =
                notification.extract::<DidOpenTextDocumentParams>("textDocument/didOpen")?;

            let ctx = DocumentContext::create(open_params.text_document.text);

            let mut s = state.write().map_err(|_| ServerError::new("Conflict"))?;
            s.insert(open_params.text_document.uri, ctx);
        }
        "textDocument/didChange" => {
            let change_params =
                notification.extract::<DidChangeTextDocumentParams>("textDocument/didChange")?;

            if let Some(change) = change_params.content_changes.last() {
                let mut s = state.write().map_err(|_| ServerError::new("Conflict"))?;
                let ctx = s
                    .get_mut(&change_params.text_document.uri)
                    .ok_or_else(|| ServerError::new("Document context missing"))?;
                ctx.text = change.text.clone();
            }
        }
        _ => {}
    };

    Ok(())
}

fn handle_request_wrapper(
    state: &RwLock<HashMap<Uri, DocumentContext>>,
    connection: &Connection,
    req: Request,
) -> Result<(), Box<dyn Error>> {
    // eprintln!("request: {}", req.method);

    let response = Response {
        id: req.id.clone(),
        response_result: handle_request(state, req).map_err(|err| ResponseError {
            code: 500,
            message: err.to_string(),
            data: None,
        }),
    };

    connection.sender.send(Message::Response(response))?;

    Ok(())
}

fn handle_request(
    state: &RwLock<HashMap<Uri, DocumentContext>>,
    req: Request,
) -> Result<serde_json::Value, Box<dyn Error>> {
    let response = match req.method.as_str() {
        "textDocument/diagnostic" => {
            let (_, params) = req.extract::<DocumentDiagnosticParams>("textDocument/diagnostic")?;

            let s = state.read().map_err(|_| ServerError::new("Conflict"))?;

            let ctx = s
                .get(&params.text_document.uri)
                .ok_or_else(|| ServerError::new("Document context missing"))?;

            let mut parser = Parser::new(&ctx.text);

            let runtime = setup(stderr());

            let mut report = FullDocumentDiagnosticReport::default();
            match parser.parse() {
                Err(err) => {
                    // Ignore this
                    if matches!(err.kind, ParseErrorKind::UnexpectedEndOfInput) {
                        return Ok(serde_json::to_value(DocumentDiagnosticReport::Unchanged(
                            RelatedUnchangedDocumentDiagnosticReport {
                                related_documents: None,
                                unchanged_document_diagnostic_report:
                                    UnchangedDocumentDiagnosticReport {
                                        result_id: String::new(),
                                    },
                            },
                        ))?);
                    }

                    let range = err.loc.map(|loc| loc_to_range(&ctx.text, loc));
                    if let Some(range) = range {
                        report
                            .items
                            .push(Diagnostic::new_simple(range, err.message()));
                    }
                }
                Ok(ast) => {
                    let errors = Validator::new(runtime).validate(&ast);

                    for err in errors {
                        let range = err
                            .loc
                            .map(|loc| loc_to_range(&ctx.text, loc))
                            .unwrap_or_else(Range::default);

                        report
                            .items
                            .push(Diagnostic::new_simple(range, err.message()));
                    }
                }
            }

            eprintln!("{report:?}");

            serde_json::to_value(DocumentDiagnosticReport::Full(
                RelatedFullDocumentDiagnosticReport {
                    related_documents: None,
                    full_document_diagnostic_report: report,
                },
            ))?
        }

        "textDocument/definition" => {
            let params: GotoDefinitionParams = serde_json::from_value(req.params)?;
            let params = params.text_document_position_params;

            if let Some((_, range, _)) = inspect(state, &params)? {
                serde_json::to_value(GotoDefinitionResponse::Scalar(Location {
                    uri: params.text_document.uri, // Can be a different file in most languages
                    range,
                }))?
            } else {
                Value::Null
            }
        }

        "textDocument/hover" => {
            let params: HoverParams = serde_json::from_value(req.params)?;
            let params = params.text_document_position_params;

            if let Some((ref_range, def_range, reference)) = inspect(state, &params)? {
                let content = format!(
                    "{}: `{}`\n\nDefined at: line {}, col {}",
                    reference.name,
                    reference.script_type,
                    def_range.start.line + 1,
                    def_range.start.character + 1
                );

                serde_json::to_value(Hover {
                    contents: HoverContents::Scalar(MarkedString::String(content.to_string())),
                    range: Some(ref_range),
                })?
            } else {
                Value::Null
            }
        }
        _ => Value::Null,
    };

    Ok(response)
}

fn inspect(
    state: &RwLock<HashMap<Uri, DocumentContext>>,
    params: &TextDocumentPositionParams,
) -> Result<Option<(Range, Range, Reference)>, Box<dyn Error>> {
    let s = state.read().map_err(|_| ServerError::new("Conflict"))?;

    let ctx = s
        .get(&params.text_document.uri)
        .ok_or_else(|| ServerError::new("Document context missing"))?;

    let Some(offset) = pos_to_offset(&ctx.text, params.position) else {
        return Ok(None);
    };

    let Ok(ast) = Parser::new(&ctx.text).parse() else {
        return Ok(None);
    };

    let runtime = setup(stderr());
    let mut inspector = Inspector::new(runtime, offset);

    Ok(inspector.inspect(&ast).map(|reference| {
        (
            loc_to_range(&ctx.text, reference.ref_loc),
            loc_to_range(&ctx.text, reference.def_loc),
            reference,
        )
    }))
}

fn pos_to_offset(source: &str, pos: Position) -> Option<usize> {
    let mut o: usize = 0;
    for (n, line) in source.lines().enumerate() {
        if n == usize::try_from(pos.line).ok()? {
            return Some(o + usize::try_from(pos.character).ok()?);
        }

        o = o + line.len() + 1;
    }

    None
}

fn offset_to_pos(source: &str, offset: usize) -> Position {
    let mut start = Position {
        line: 0,
        character: 0,
    };

    let mut pos = 0;
    for (n, line) in source.lines().enumerate() {
        if offset >= pos && offset <= pos + line.len() {
            start.line = n as u32;
            start.character = (offset - pos) as u32;
        }

        pos = pos + line.len() + 1;
    }

    start
}

fn loc_to_range(source: &str, loc: Loc) -> Range {
    Range {
        start: offset_to_pos(source, loc.start),
        end: offset_to_pos(source, loc.end),
    }
}

#[derive(Debug, Clone)]
pub struct ServerError(String);

impl ServerError {
    pub(crate) fn new(msg: impl Into<String>) -> Self {
        Self(msg.into())
    }
}

impl Error for ServerError {}

impl fmt::Display for ServerError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.0, f)
    }
}
