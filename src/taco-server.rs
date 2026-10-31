use lsp_server::{Connection, Message, Request, Response, ResponseError};
use lsp_types::{
    ClientCapabilities, Diagnostic, DiagnosticOptions, DiagnosticServerCapabilities,
    DidChangeTextDocumentParams, DidOpenTextDocumentParams, DocumentDiagnosticParams,
    DocumentDiagnosticReport, FullDocumentDiagnosticReport, InitializeParams, InitializeResult,
    Position, Range, RelatedFullDocumentDiagnosticReport, ServerCapabilities, ServerInfo,
    TextDocumentSyncCapability, TextDocumentSyncKind, Uri,
};
use serde_json::Value;
use std::collections::HashMap;
use std::error::Error;
use std::fmt;
use std::io::stderr;
use std::sync::RwLock;
use taco::lexer::Loc;
use taco::parser::Parser;
use taco::setup;
use taco::validate::Validator;

fn main() -> Result<(), Box<dyn Error>> {
    let (connection, io_threads) = Connection::stdio();

    // Run the server
    let (id, params) = connection.initialize_start()?;

    let init_params: InitializeParams = serde_json::from_value(params).unwrap();
    let _client_capabilities: ClientCapabilities = init_params.capabilities;

    let initialize_data = serde_json::to_value(InitializeResult {
        capabilities: ServerCapabilities {
            text_document_sync: Some(TextDocumentSyncCapability::Kind(TextDocumentSyncKind::FULL)),
            diagnostic_provider: Some(DiagnosticServerCapabilities::Options(
                DiagnosticOptions::default(),
            )),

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
                    let range = err.loc.map(|loc| locate_error(&ctx.text, loc));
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
                            .map(|loc| locate_error(&ctx.text, loc))
                            .unwrap_or_else(Range::default);

                        report
                            .items
                            .push(Diagnostic::new_simple(range, err.message()));
                    }
                }
            }

            serde_json::to_value(DocumentDiagnosticReport::Full(
                RelatedFullDocumentDiagnosticReport {
                    related_documents: None,
                    full_document_diagnostic_report: report,
                },
            ))?
        }

        _ => Value::Null,
    };

    Ok(response)
}

fn locate_error(source: &str, loc: Loc) -> Range {
    let mut start = Position {
        line: 0,
        character: 0,
    };
    let mut end = Position {
        line: 0,
        character: 0,
    };

    // XXX Support multi-line
    let mut pos = 0;
    for (n, line) in source.lines().enumerate() {
        if loc.start >= pos && loc.start <= pos + line.len() && loc.end <= pos + line.len() {
            start.line = n as u32;
            start.character = (loc.start - pos) as u32;
            end.line = n as u32;
            end.character = (loc.end - pos) as u32;
        }

        pos = pos + line.len() + 1;
    }

    Range { start, end }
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
