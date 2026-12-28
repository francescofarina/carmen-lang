//! The stdio transport for Carmen's editor services.

use crate::editor::{parser_offset, signature_help_in_project, source_completions, source_hover};
use crate::errors::CarmenError;
use crate::lexer::{source_bindings, syntax_spans, SyntaxKind};
use crate::project::ProjectSource;
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, Response};
use serde_json::{json, Value};
use std::collections::HashMap;
use std::error::Error;
use std::ops::Range;
use std::path::{Path, PathBuf};

#[path = "lsp_ide.rs"]
mod ide;

const TOKEN_TYPES: [&str; 9] = [
    "keyword",
    "number",
    "enumMember",
    "modifier",
    "string",
    "comment",
    "decorator",
    "operator",
    "function",
];

pub(crate) fn run() -> Result<(), Box<dyn Error>> {
    let (connection, threads) = Connection::stdio();
    connection.initialize(json!({
        "positionEncoding": "utf-16",
        "textDocumentSync": {"openClose": true, "change": 1},
        "completionProvider": {"triggerCharacters": ["@", "|", "("]},
        "signatureHelpProvider": {"triggerCharacters": ["(", ","]},
        "hoverProvider": true,
        "definitionProvider": true,
        "referencesProvider": true,
        "documentSymbolProvider": true,
        "documentFormattingProvider": true,
        "codeActionProvider": true,
        "inlayHintProvider": true,
        "executeCommandProvider": {"commands": ["carmen.evaluate", "carmen.audition", "carmen.tryPassage"]},
        "semanticTokensProvider": {
            "legend": {"tokenTypes": TOKEN_TYPES, "tokenModifiers": []},
            "full": true
        }
    }))?;
    let mut documents = HashMap::new();
    for message in &connection.receiver {
        match message {
            Message::Request(request) => {
                if connection.handle_shutdown(&request)? {
                    break;
                }
                connection.sender.send(answer(request, &documents).into())?;
            }
            Message::Notification(notification) => {
                if notification.method == "exit" {
                    return Err("Language server received exit before shutdown".into());
                }
                if let Some(uri) = update_document(notification, &mut documents) {
                    let has_includes = documents.values().any(|doc| doc.text.contains("include"));
                    let drafts = if has_includes {
                        project_drafts(&documents)
                    } else {
                        Drafts::new()
                    };
                    if let Some(doc) = documents.get(&uri) {
                        publish_diagnostics(&connection, &uri, Some(doc), &drafts)?;
                    } else {
                        publish_diagnostics(&connection, &uri, None, &drafts)?;
                    }
                    if has_includes {
                        for (key, doc) in &documents {
                            if *key != uri && doc.text.contains("include") {
                                publish_diagnostics(&connection, key, Some(doc), &drafts)?;
                            }
                        }
                    }
                }
            }
            Message::Response(_) => {}
        }
    }
    drop(connection);
    threads.join()?;
    Ok(())
}

struct Document {
    text: String,
    version: i64,
    path: Option<PathBuf>,
}

type Documents = HashMap<String, Document>;
type Drafts = HashMap<PathBuf, String>;

fn update_document(notification: Notification, docs: &mut Documents) -> Option<String> {
    let params = notification.params;
    let document = &params["textDocument"];
    let uri = document["uri"].as_str()?;
    match notification.method.as_str() {
        "textDocument/didOpen" => {
            docs.insert(
                uri.to_owned(),
                Document {
                    text: document["text"].as_str()?.to_owned(),
                    version: document["version"].as_i64()?,
                    path: file_path(uri),
                },
            );
        }
        "textDocument/didChange" => {
            let doc = docs.get_mut(uri)?;
            let version = document["version"].as_i64()?;
            let changes = params["contentChanges"].as_array()?;
            if version <= doc.version || changes.iter().any(|change| change.get("range").is_some())
            {
                return None;
            }
            doc.text = changes.last()?.get("text")?.as_str()?.to_owned();
            doc.version = version;
        }
        "textDocument/didClose" => {
            docs.remove(uri);
        }
        _ => return None,
    }
    Some(uri.to_owned())
}

fn answer(request: Request, docs: &Documents) -> Response {
    if let Some(response) = ide::handle(&request, docs) {
        return response;
    }
    let method = request.method.as_str();
    if method == "workspace/executeCommand" {
        let command = request.params["command"].as_str().unwrap_or("");
        if !matches!(
            command,
            "carmen.evaluate" | "carmen.audition" | "carmen.tryPassage"
        ) {
            return Response::new_err(
                request.id,
                ErrorCode::MethodNotFound as i32,
                "Unknown Carmen editor command".into(),
            );
        }
        let arguments = &request.params["arguments"];
        let result = if command == "carmen.tryPassage" {
            passage_trial(arguments, docs)
        } else {
            experiment(arguments, docs).and_then(|value| {
                if command == "carmen.audition" {
                    crate::audition::render(&value).map(|preview| {
                        json!({"wav": base64_encode(&preview.wav), "truncated": preview.truncated})
                    })
                } else {
                    Ok(json!(value.to_string()))
                }
            })
        };
        return match result {
            Ok(result) => Response::new_ok(request.id, result),
            Err(error) => Response::new_err(request.id, ErrorCode::RequestFailed as i32, error),
        };
    }
    if !matches!(
        method,
        "textDocument/completion"
            | "textDocument/hover"
            | "textDocument/signatureHelp"
            | "textDocument/semanticTokens/full"
    ) {
        return Response::new_err(
            request.id,
            ErrorCode::MethodNotFound as i32,
            "Unknown Carmen language server method".into(),
        );
    }
    let params = &request.params;
    let document = params["textDocument"]["uri"]
        .as_str()
        .and_then(|uri| docs.get(uri));
    if method == "textDocument/semanticTokens/full" {
        return Response::new_ok(
            request.id,
            document.map(|doc| json!({"data": semantic_tokens(&doc.text)})),
        );
    }
    let position = &params["position"];
    let (Some(line), Some(column)) = (position["line"].as_u64(), position["character"].as_u64())
    else {
        return Response::new_err(
            request.id,
            ErrorCode::InvalidParams as i32,
            "Expected a document position".into(),
        );
    };
    let result = document.and_then(|doc| {
        let cursor = byte_offset(&doc.text, line, column)?;
        let names = || include_names(doc, cursor, docs);
        if method == "textDocument/completion" {
            let (range, candidates) = source_completions(&doc.text, cursor, names())?;
            let range = text_range(&doc.text, range);
            let items = candidates.into_iter().map(|label| {
                json!({"label": label, "textEdit": {"range": range, "newText": label}})
            }).collect::<Vec<_>>();
            Some(json!(items))
        } else if method == "textDocument/signatureHelp" {
            let help = signature_help_in_project(&doc.text, cursor, names())?;
            let parameters: Vec<Value> = help
                .parameters
                .into_iter()
                .map(|param| json!({"label": param}))
                .collect();
            Some(json!({
                "signatures": [{
                    "label": help.signature,
                    "documentation": help.summary,
                    "parameters": parameters,
                }],
                "activeSignature": 0,
                "activeParameter": help.active_parameter,
            }))
        } else {
            let (range, help) = source_hover(&doc.text, cursor, names())?;
            Some(json!({
                "range": text_range(&doc.text, range),
                "contents": {"kind": "plaintext", "value": format!("{}\n{}", help.signature(), help.summary)}
            }))
        }
    });
    Response::new_ok(request.id, result)
}

fn passage_trial(arguments: &Value, docs: &Documents) -> Result<Value, String> {
    let uri = arguments[0].as_str().ok_or("Choose an entry document")?;
    let document = docs
        .get(uri)
        .ok_or("Open the score entry before trying a passage")?;
    let input = &arguments[1];
    let number = |name: &str| {
        input[name]
            .as_u64()
            .and_then(|number| usize::try_from(number).ok())
            .ok_or_else(|| format!("Supply a positive {name} number"))
    };
    let movement = number("movement")?;
    let first = number("first")?;
    let last = number("last")?;
    let voice = input["voice"].as_str().ok_or("Choose a player")?;
    let expression = input["expression"]
        .as_str()
        .ok_or("Enter a phrase expression")?;
    let source = crate::editor::passage_trial_source(
        &document.text,
        voice,
        movement,
        first,
        last,
        expression,
    )
    .map_err(|error| error.to_string())?;
    let drafts = project_drafts(docs);
    let audition = |entry: &str| {
        let expanded = if let Some(path) = &document.path {
            ProjectSource::expand_with_drafts(path, entry.into(), &drafts)
                .map_err(|error| error.to_string())?
                .source
        } else {
            entry.into()
        };
        let value = crate::run(&expanded).map_err(|error| error.to_string())?;
        crate::audition::render_bars(&value, Some((movement, first, last)))
    };
    let before = audition(&document.text)?;
    let after = audition(&source)?;
    Ok(json!({
        "source": source,
        "before": base64_encode(&before.wav),
        "after": base64_encode(&after.wav),
        "truncated": before.truncated || after.truncated,
        "version": document.version,
    }))
}

fn experiment(arguments: &Value, docs: &Documents) -> Result<crate::Value, String> {
    let uri = arguments[0].as_str().ok_or("Choose an entry document")?;
    let document = docs
        .get(uri)
        .ok_or("Open the Carmen entry document before evaluating")?;
    let snippet = arguments[1]
        .as_str()
        .ok_or("Enter a Carmen expression to try")?;
    let project = if let Some(path) = &document.path {
        ProjectSource::expand_with_drafts(path, document.text.clone(), &project_drafts(docs))
            .map_err(|error| error.to_string())?
            .source
    } else {
        document.text.clone()
    };
    let source =
        crate::editor::experiment_source(&project, snippet).map_err(|error| error.to_string())?;
    crate::run(&source).map_err(|error| error.to_string())
}

fn semantic_tokens(source: &str) -> Vec<usize> {
    let mut data = Vec::new();
    let mut scanned = 0;
    let (mut line, mut column) = (0, 0);
    let (mut last_line, mut last_column) = (0, 0);
    for span in syntax_spans(source) {
        let gap = &source[scanned..span.range.start];
        if let Some((lines, tail)) = gap.rsplit_once('\n') {
            line += 1 + lines.bytes().filter(|&byte| byte == b'\n').count();
            column = tail.encode_utf16().count();
        } else {
            column += gap.encode_utf16().count();
        }
        let kind = match span.kind {
            SyntaxKind::Keyword => 0,
            SyntaxKind::Number => 1,
            SyntaxKind::Pitch => 2,
            SyntaxKind::Marking => 3,
            SyntaxKind::String => 4,
            SyntaxKind::Comment => 5,
            SyntaxKind::Metadata => 6,
            SyntaxKind::Operator => 7,
            SyntaxKind::Function => 8,
        };
        for chunk in source[span.range.clone()].split_inclusive('\n') {
            let length = chunk.trim_end_matches(['\r', '\n']).encode_utf16().count();
            if length != 0 {
                let delta = if line == last_line {
                    column - last_column
                } else {
                    column
                };
                data.extend([line - last_line, delta, length, kind, 0]);
                (last_line, last_column) = (line, column);
            }
            if chunk.ends_with('\n') {
                line += 1;
                column = 0;
            } else {
                column += chunk.encode_utf16().count();
            }
        }
        scanned = span.range.end;
    }
    data
}

fn file_path(uri: &str) -> Option<PathBuf> {
    let path = uri.strip_prefix("file:")?;
    let path = match path.strip_prefix("//") {
        Some(authority) if authority.starts_with('/') => authority,
        Some(authority) => {
            let (host, _) = authority.split_once('/')?;
            if !host.eq_ignore_ascii_case("localhost") {
                return None;
            }
            &authority[host.len()..]
        }
        None => path,
    };
    if !path.starts_with('/') || path.contains(['?', '#']) {
        return None;
    }
    let decoded = percent_decode(path)?;
    #[cfg(windows)]
    let decoded = decoded.strip_prefix('/').unwrap_or(&decoded);
    let path = PathBuf::from(decoded);
    path.is_absolute()
        .then(|| path.canonicalize().unwrap_or(path))
}

fn percent_decode(input: &str) -> Option<String> {
    let bytes = input.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' {
            if let (Some(hi), Some(lo)) = (
                bytes.get(i + 1).and_then(|&b| (b as char).to_digit(16)),
                bytes.get(i + 2).and_then(|&b| (b as char).to_digit(16)),
            ) {
                out.push(((hi << 4) | lo) as u8);
                i += 3;
                continue;
            }
        }
        out.push(bytes[i]);
        i += 1;
    }
    String::from_utf8(out).ok()
}

fn base64_encode(bytes: &[u8]) -> String {
    const TABLE: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut out = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let b0 = u32::from(chunk[0]);
        let b1 = u32::from(*chunk.get(1).unwrap_or(&0));
        let b2 = u32::from(*chunk.get(2).unwrap_or(&0));
        let n = (b0 << 16) | (b1 << 8) | b2;
        out.push(TABLE[((n >> 18) & 63) as usize] as char);
        out.push(TABLE[((n >> 12) & 63) as usize] as char);
        out.push(if chunk.len() > 1 {
            TABLE[((n >> 6) & 63) as usize] as char
        } else {
            '='
        });
        out.push(if chunk.len() > 2 {
            TABLE[(n & 63) as usize] as char
        } else {
            '='
        });
    }
    out
}

fn project_drafts(docs: &Documents) -> Drafts {
    docs.values()
        .filter_map(|doc| Some((doc.path.clone()?, doc.text.clone())))
        .collect()
}

fn include_names(document: &Document, cursor: usize, docs: &Documents) -> Vec<String> {
    let mut names = Vec::new();
    // Each include occupies its own line and only affects code that follows it.
    let prefix = document.text[..cursor]
        .rsplit_once('\n')
        .map_or("", |(lines, _)| lines);
    if let Some(path) = document
        .path
        .as_ref()
        .filter(|_| prefix.contains("include"))
    {
        let _ = ProjectSource::outline_with_sources(
            path,
            prefix.to_owned(),
            &project_drafts(docs),
            |source_path, text| {
                if source_path != path {
                    names.extend(source_bindings(text, None));
                }
            },
        );
    }
    names
}

fn publish_diagnostics(
    connection: &Connection,
    uri: &str,
    document: Option<&Document>,
    drafts: &Drafts,
) -> Result<(), Box<dyn Error>> {
    let diagnostics = document
        .map(|doc| diagnostics_for(doc, drafts))
        .unwrap_or_default();
    let mut params = json!({"uri": uri, "diagnostics": diagnostics});
    if let Some(doc) = document {
        params["version"] = json!(doc.version);
    }
    connection
        .sender
        .send(Notification::new("textDocument/publishDiagnostics".into(), params).into())?;
    Ok(())
}

fn diagnostics_for(doc: &Document, drafts: &Drafts) -> Vec<Value> {
    let evaluated = if let Some(path) = doc.path.as_ref().filter(|_| doc.text.contains("include")) {
        match ProjectSource::expand_with_drafts(path, doc.text.clone(), drafts) {
            Ok(project) => {
                if let Err(err) = crate::parse(&project.source) {
                    let diagnostic = project.diagnose(err);
                    return vec![diagnostic_value(
                        doc,
                        path,
                        diagnostic.path,
                        diagnostic.error,
                    )];
                }
                crate::run(&project.source).ok()
            }
            Err(error) => {
                return vec![diagnostic_value(doc, path, &error.path, error.error)];
            }
        }
    } else {
        if let Err(error) = crate::parse(&doc.text) {
            return vec![diagnostic_value(doc, Path::new(""), Path::new(""), error)];
        }
        crate::run(&doc.text).ok()
    };
    let Some(crate::Value::Score(score)) = evaluated else {
        return Vec::new();
    };
    crate::analysis::score_warnings(&score)
        .into_iter()
        .map(|message| {
            json!({
                "range": text_range(&doc.text, 0..0),
                "severity": 2,
                "source": "carmen",
                "message": message
            })
        })
        .collect()
}

fn diagnostic_value(doc: &Document, entry: &Path, origin: &Path, error: CarmenError) -> Value {
    let (range, message) = if entry == origin {
        let start = parser_offset(&doc.text, error.span.start);
        let end = parser_offset(&doc.text, error.span.end).max(start);
        (start..end, error.source.to_string())
    } else {
        (
            0..0,
            format!(
                "{}:{}: {}",
                origin.display(),
                error.span.start,
                error.source
            ),
        )
    };
    json!({"range": text_range(&doc.text, range), "severity": 1, "source": "carmen", "message": message})
}

fn line_start(source: &str, line: u64) -> Option<usize> {
    let mut lines = source.split_inclusive('\n');
    let mut offset = 0;
    for _ in 0..line {
        let previous = lines.next()?;
        if !previous.ends_with('\n') {
            return None;
        }
        offset += previous.len();
    }
    Some(offset)
}

fn byte_offset(source: &str, line: u64, column: u64) -> Option<usize> {
    let start = line_start(source, line)?;
    let text = source[start..].split('\n').next()?;
    let text = text.strip_suffix('\r').unwrap_or(text);
    let mut units = 0;
    for (offset, character) in text.char_indices() {
        if units == column {
            return Some(start + offset);
        }
        units += character.len_utf16() as u64;
        if units > column {
            return None;
        }
    }
    (units == column).then_some(start + text.len())
}

fn text_range(source: &str, range: Range<usize>) -> Value {
    let clamp = |offset: usize| {
        let mut pos = offset.min(source.len());
        while pos > 0 && !source.is_char_boundary(pos) {
            pos -= 1;
        }
        pos
    };
    let start = clamp(range.start);
    let end = clamp(range.end).max(start);
    let position = |offset| {
        let before = &source[..offset];
        let line_start = before.rfind('\n').map_or(0, |newline| newline + 1);
        json!({
            "line": before.bytes().filter(|&byte| byte == b'\n').count(),
            "character": before[line_start..].encode_utf16().count()
        })
    };
    json!({"start": position(start), "end": position(end)})
}
