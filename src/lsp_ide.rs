use super::{byte_offset, project_drafts, text_range, Document, Documents};
use crate::ast::{Expression, Literal, SpannedExpression, SpannedStatement, Statement};
use crate::editor::{
    entry_statements, format_source, identifier_at, identifier_occurrences, source_code_actions,
    source_definition, source_inlay_hints, span_byte_range,
};
use crate::errors::Span;
use crate::project::ProjectSource;
use lsp_server::{Request, Response};
use serde_json::{json, Value};
use std::collections::HashSet;
use std::ops::Range;
use std::path::Path;

pub(super) fn handle(request: &Request, docs: &Documents) -> Option<Response> {
    let method = request.method.as_str();
    let result = match method {
        "textDocument/definition" => definition(&request.params, docs),
        "textDocument/references" => references(&request.params, docs),
        "textDocument/documentSymbol" => document_symbols(&request.params, docs),
        "textDocument/formatting" => formatting(&request.params, docs),
        "textDocument/codeAction" => code_actions(&request.params, docs),
        "textDocument/inlayHint" => inlay_hints(&request.params, docs),
        _ => return None,
    };
    Some(Response::new_ok(request.id.clone(), result))
}

fn doc_and_cursor<'a>(
    params: &'a Value,
    docs: &'a Documents,
) -> Option<(&'a str, &'a Document, usize)> {
    let uri = params["textDocument"]["uri"].as_str()?;
    let doc = docs.get(uri)?;
    let line = params["position"]["line"].as_u64()?;
    let character = params["position"]["character"].as_u64()?;
    let cursor = byte_offset(&doc.text, line, character)?;
    Some((uri, doc, cursor))
}

fn definition(params: &Value, docs: &Documents) -> Value {
    let Some((uri, doc, cursor)) = doc_and_cursor(params, docs) else {
        return Value::Null;
    };
    let drafts = project_drafts(docs);
    let Some(target) = source_definition(&doc.text, cursor, doc.path.as_deref(), &drafts) else {
        return Value::Null;
    };

    if let Some(target_path) = target.file {
        let target_uri = uri_for_path(&target_path, docs);
        let range = if target.range == (0..0) {
            json!({"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}})
        } else if let Some(target_doc) = docs
            .values()
            .find(|d| d.path.as_ref() == Some(&target_path))
        {
            text_range(&target_doc.text, target.range)
        } else if let Ok(text) = std::fs::read_to_string(&target_path) {
            text_range(&text, target.range)
        } else {
            json!({"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}})
        };
        return json!({
            "uri": target_uri,
            "range": range,
        });
    }

    json!({
        "uri": uri,
        "range": text_range(&doc.text, target.range),
    })
}

fn references(params: &Value, docs: &Documents) -> Value {
    let Some((uri, doc, cursor)) = doc_and_cursor(params, docs) else {
        return json!([]);
    };
    let Some(name) = identifier_at(&doc.text, cursor) else {
        return json!([]);
    };

    let mut locations = Vec::new();
    let mut seen_uris = HashSet::new();
    for range in identifier_occurrences(&doc.text, name) {
        locations.push(json!({
            "uri": uri,
            "range": text_range(&doc.text, range),
        }));
    }
    seen_uris.insert(uri.to_string());

    if let Some(entry_path) = doc.path.as_ref().filter(|_| doc.text.contains("include")) {
        let _ = ProjectSource::outline_with_sources(
            entry_path,
            doc.text.clone(),
            &project_drafts(docs),
            |source_path, text| {
                let target_uri = uri_for_path(source_path, docs);
                if seen_uris.insert(target_uri.clone()) {
                    for range in identifier_occurrences(text, name) {
                        locations.push(json!({
                            "uri": target_uri,
                            "range": text_range(text, range),
                        }));
                    }
                }
            },
        );
    }

    Value::Array(locations)
}

fn document_symbols(params: &Value, docs: &Documents) -> Value {
    let Some(uri) = params["textDocument"]["uri"].as_str() else {
        return json!([]);
    };
    let Some(doc) = docs.get(uri) else {
        return json!([]);
    };
    let Ok(statements) = entry_statements(&doc.text) else {
        return json!([]);
    };
    let mut symbols = Vec::new();
    collect_statement_symbols(&doc.text, &statements, &mut symbols);
    Value::Array(symbols)
}

fn collect_statement_symbols(source: &str, statements: &[SpannedStatement], out: &mut Vec<Value>) {
    for stmt in statements {
        match &stmt.node {
            Statement::VariableDeclaration { name, value } => {
                out.push(make_symbol(
                    source,
                    name,
                    13,
                    &stmt.span,
                    &stmt.span,
                    Vec::new(),
                ));
                let _ = value;
            }
            Statement::ControlDeclaration { name, value, .. } => {
                out.push(make_symbol(
                    source,
                    name,
                    7,
                    &stmt.span,
                    &value.span,
                    Vec::new(),
                ));
            }
            Statement::FunctionDeclaration { name, .. } => {
                out.push(make_symbol(
                    source,
                    name,
                    12,
                    &stmt.span,
                    &stmt.span,
                    Vec::new(),
                ));
            }
            Statement::Metadata { key, value } if key == "rehearsal" => {
                let label = match &value.node {
                    Expression::Literal(Literal::String(text)) => format!("@rehearsal \"{text}\""),
                    _ => "@rehearsal".to_string(),
                };
                out.push(make_symbol(
                    source,
                    &label,
                    20,
                    &stmt.span,
                    &stmt.span,
                    Vec::new(),
                ));
            }
            Statement::Expression(expr) => {
                collect_expression_symbols(source, expr, out);
            }
            _ => {}
        }
    }
}

fn collect_expression_symbols(source: &str, expr: &SpannedExpression, out: &mut Vec<Value>) {
    match &expr.node {
        Expression::Score { name, body } => {
            let label = match name.as_deref().map(|n| &n.node) {
                Some(Expression::Literal(Literal::String(title))) => format!("score \"{title}\""),
                _ => "score".to_string(),
            };
            let mut children = Vec::new();
            collect_expression_symbols(source, body, &mut children);
            out.push(make_symbol(
                source, &label, 2, &expr.span, &expr.span, children,
            ));
        }
        Expression::Movement { name, body } => {
            let label = match name.as_deref().map(|n| &n.node) {
                Some(Expression::Literal(Literal::String(title))) => {
                    format!("movement \"{title}\"")
                }
                _ => "movement".to_string(),
            };
            let mut children = Vec::new();
            collect_expression_symbols(source, body, &mut children);
            out.push(make_symbol(
                source, &label, 3, &expr.span, &expr.span, children,
            ));
        }
        Expression::Part { name, body } => {
            let label = match name.as_deref().map(|n| &n.node) {
                Some(Expression::Literal(Literal::String(title))) => format!("part \"{title}\""),
                _ => "part".to_string(),
            };
            let mut children = Vec::new();
            collect_expression_symbols(source, body, &mut children);
            out.push(make_symbol(
                source, &label, 5, &expr.span, &expr.span, children,
            ));
        }
        Expression::Staff { body, .. } | Expression::Timeline { body } => {
            collect_expression_symbols(source, body, out);
        }
        Expression::Block { statements } => {
            collect_statement_symbols(source, statements, out);
        }
        _ => {}
    }
}

fn make_symbol(
    source: &str,
    name: &str,
    kind: u64,
    full_span: &Span,
    selection_span: &Span,
    children: Vec<Value>,
) -> Value {
    let full = span_byte_range(source, full_span);
    let sel_raw = span_byte_range(source, selection_span);
    let sel_start = sel_raw.start.clamp(full.start, full.end);
    let sel_end = sel_raw.end.clamp(sel_start, full.end);
    let mut obj = json!({
        "name": name,
        "kind": kind,
        "range": text_range(source, full),
        "selectionRange": text_range(source, sel_start..sel_end),
    });
    if !children.is_empty() {
        obj["children"] = Value::Array(children);
    }
    obj
}

fn formatting(params: &Value, docs: &Documents) -> Value {
    let Some(uri) = params["textDocument"]["uri"].as_str() else {
        return json!([]);
    };
    let Some(doc) = docs.get(uri) else {
        return json!([]);
    };
    let Ok(formatted) = format_source(&doc.text) else {
        return json!([]);
    };
    if formatted == doc.text {
        return json!([]);
    }
    json!([{
        "range": text_range(&doc.text, 0..doc.text.len()),
        "newText": formatted,
    }])
}

fn code_actions(params: &Value, docs: &Documents) -> Value {
    let Some(uri) = params["textDocument"]["uri"].as_str() else {
        return json!([]);
    };
    let Some(doc) = docs.get(uri) else {
        return json!([]);
    };

    let selection = (|| {
        let sl = params["range"]["start"]["line"].as_u64()?;
        let sc = params["range"]["start"]["character"].as_u64()?;
        let el = params["range"]["end"]["line"].as_u64()?;
        let ec = params["range"]["end"]["character"].as_u64()?;
        let start = byte_offset(&doc.text, sl, sc)?;
        let end = byte_offset(&doc.text, el, ec)?;
        Some(start..end)
    })()
    .unwrap_or(0..0);

    let diagnostic_message = params["context"]["diagnostics"]
        .as_array()
        .and_then(|diags| diags.first())
        .and_then(|diag| diag["message"].as_str());

    let actions = source_code_actions(&doc.text, selection, diagnostic_message)
        .into_iter()
        .map(|action| {
            json!({
                "title": action.title,
                "kind": action.kind,
                "edit": {
                    "changes": {
                        (uri): [{
                            "range": text_range(&doc.text, action.range),
                            "newText": action.replacement,
                        }]
                    }
                }
            })
        })
        .collect();

    Value::Array(actions)
}

fn inlay_hints(params: &Value, docs: &Documents) -> Value {
    let Some(uri) = params["textDocument"]["uri"].as_str() else {
        return json!([]);
    };
    let Some(doc) = docs.get(uri) else {
        return json!([]);
    };

    let range_bounds: Option<Range<usize>> = params.get("range").and_then(|r| {
        let s = byte_offset(
            &doc.text,
            r["start"]["line"].as_u64()?,
            r["start"]["character"].as_u64()?,
        )?;
        let e = byte_offset(
            &doc.text,
            r["end"]["line"].as_u64()?,
            r["end"]["character"].as_u64()?,
        )?;
        Some(s..e)
    });

    let drafts = project_drafts(docs);
    let hints = source_inlay_hints(&doc.text, doc.path.as_deref(), &drafts)
        .into_iter()
        .filter(|hint| {
            range_bounds
                .as_ref()
                .is_none_or(|bounds| hint.offset >= bounds.start && hint.offset <= bounds.end)
        })
        .map(|hint| {
            let before = &doc.text[..hint.offset];
            let line_start = before.rfind('\n').map_or(0, |n| n + 1);
            let lsp_kind = if hint.kind == "forte" { 1 } else { 2 };
            json!({
                "position": {
                    "line": before.bytes().filter(|&b| b == b'\n').count(),
                    "character": before[line_start..].encode_utf16().count(),
                },
                "label": hint.label,
                "kind": lsp_kind,
                "paddingLeft": true,
            })
        })
        .collect();

    Value::Array(hints)
}

fn uri_for_path(path: &Path, docs: &Documents) -> String {
    if let Some((uri, _)) = docs.iter().find(|(_, d)| d.path.as_deref() == Some(path)) {
        return uri.clone();
    }
    path_to_uri(path)
}

fn path_to_uri(path: &Path) -> String {
    let abs = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
    let raw = abs.to_string_lossy();
    let mut out = String::from("file://");
    for byte in raw.as_bytes() {
        match *byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'/' | b'-' | b'_' | b'.' | b'~' => {
                out.push(*byte as char)
            }
            _ => out.push_str(&format!("%{byte:02X}")),
        }
    }
    out
}
