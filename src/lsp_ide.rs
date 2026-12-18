use super::{byte_offset, parser_offset, project_drafts, text_range, Document, Documents};
use crate::ast::{Expression, Literal, SpannedExpression, SpannedStatement, Statement};
use crate::common::fraction::Fraction;
use crate::core::{PitchClass, PitchClassSet};
use crate::editor::{entry_statements, format_source};
use crate::errors::{Position, Span};
use crate::interpreter::builtins::forte_label_for_pcs;
use crate::lexer::{syntax_spans, SyntaxKind, TokenType};
use crate::project::ProjectSource;
use lsp_server::{Request, Response};
use serde_json::{json, Value};
use std::collections::HashSet;
use std::ops::Range;
use std::path::{Path, PathBuf};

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

    if let Some(target_path) = include_path_at_cursor(doc, cursor) {
        return json!({
            "uri": path_to_uri(&target_path),
            "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
        });
    }

    let Some(name) = identifier_at(&doc.text, cursor) else {
        return Value::Null;
    };

    if let Some(range) = find_declaration_range(&doc.text, name) {
        return json!({
            "uri": uri,
            "range": text_range(&doc.text, range),
        });
    }

    if let Some(entry_path) = doc.path.as_ref().filter(|_| doc.text.contains("include")) {
        let mut found: Option<Value> = None;
        let _ = ProjectSource::outline_with_sources(
            entry_path,
            doc.text.clone(),
            &project_drafts(docs),
            |source_path, text| {
                if found.is_none() && source_path != entry_path {
                    if let Some(range) = find_declaration_range(text, name) {
                        let target_uri = uri_for_path(source_path, docs);
                        found = Some(json!({
                            "uri": target_uri,
                            "range": text_range(text, range),
                        }));
                    }
                }
            },
        );
        if let Some(loc) = found {
            return loc;
        }
    }

    Value::Null
}

fn include_path_at_cursor(doc: &Document, cursor: usize) -> Option<PathBuf> {
    let base_dir = doc.path.as_ref()?.parent()?;
    let tokens = crate::tokenize(&doc.text).ok()?;
    for pair in tokens.windows(2) {
        if matches!(&pair[0].token_type, TokenType::Identifier(kw) if kw == "include") {
            if let TokenType::String(rel) = &pair[1].token_type {
                let start = parser_offset(&doc.text, pair[1].span.start);
                let end = parser_offset(&doc.text, pair[1].span.end).max(start);
                if cursor >= start && cursor <= end {
                    let candidate = base_dir.join(rel);
                    if candidate.exists() {
                        return Some(candidate);
                    }
                }
            }
        }
    }
    None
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
    let mut actions = Vec::new();

    if let (Some(sl), Some(sc), Some(el), Some(ec)) = (
        params["range"]["start"]["line"].as_u64(),
        params["range"]["start"]["character"].as_u64(),
        params["range"]["end"]["line"].as_u64(),
        params["range"]["end"]["character"].as_u64(),
    ) {
        if let (Some(start), Some(end)) = (
            byte_offset(&doc.text, sl, sc),
            byte_offset(&doc.text, el, ec),
        ) {
            if start < end {
                let selected = doc.text[start..end].trim();
                if !selected.is_empty() && !selected.ends_with(';') {
                    for (title, wrapped) in [
                        (
                            "Wrap with transpose(..., 2)",
                            format!("transpose({selected}, 2)"),
                        ),
                        (
                            "Wrap with retrograde(...)",
                            format!("retrograde({selected})"),
                        ),
                        (
                            "Wrap with tonality_map(..., C major)",
                            format!("tonality_map({selected}, scale(c4, \"major\"))"),
                        ),
                    ] {
                        actions.push(json!({
                            "title": title,
                            "kind": "refactor.rewrite",
                            "edit": {
                                "changes": {
                                    (uri): [{
                                        "range": params["range"],
                                        "newText": wrapped,
                                    }]
                                }
                            }
                        }));
                    }
                }
            }
        }
    }

    if let Ok(formatted) = format_source(&doc.text) {
        if formatted != doc.text {
            actions.push(json!({
                "title": "Format score",
                "kind": "source.formatDocument",
                "edit": {
                    "changes": {
                        (uri): [{
                            "range": text_range(&doc.text, 0..doc.text.len()),
                            "newText": formatted,
                        }]
                    }
                }
            }));
        }
    }

    Value::Array(actions)
}

fn inlay_hints(params: &Value, docs: &Documents) -> Value {
    let Some(uri) = params["textDocument"]["uri"].as_str() else {
        return json!([]);
    };
    let Some(doc) = docs.get(uri) else {
        return json!([]);
    };
    let Ok(statements) = entry_statements(&doc.text) else {
        return json!([]);
    };

    let range_bounds = params.get("range").and_then(|r| {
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

    let mut hints = Vec::new();
    let mut interpreter = crate::Interpreter::new();
    if let Some(entry_path) = doc.path.as_ref().filter(|_| doc.text.contains("include")) {
        if let Ok(project) =
            ProjectSource::expand_with_drafts(entry_path, doc.text.clone(), &project_drafts(docs))
        {
            if let Ok(prog) = crate::parse(&project.source) {
                let _ = interpreter.interpret(&prog);
            }
        }
    } else if let Ok(prog) = crate::parse(&doc.text) {
        let _ = interpreter.interpret(&prog);
    }

    for stmt in &statements {
        collect_stmt_hints(&doc.text, stmt, &interpreter, &range_bounds, &mut hints);
    }
    Value::Array(hints)
}

fn collect_stmt_hints(
    source: &str,
    stmt: &SpannedStatement,
    interpreter: &crate::Interpreter,
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    match &stmt.node {
        Statement::VariableDeclaration { name, value } => {
            collect_expr_hints(source, value, bounds, hints);
            if !matches!(
                value.node,
                Expression::PitchClassSet { .. } | Expression::Set { .. }
            ) {
                match interpreter.get_variable(name) {
                    Some(crate::Value::List(items)) => {
                        push_phrase_duration_hint(source, &value.span, &items, bounds, hints);
                    }
                    Some(crate::Value::MusicalEvent(ev)) => {
                        push_single_event_duration_hint(source, &value.span, &ev, bounds, hints);
                    }
                    _ => {}
                }
            }
        }
        Statement::FunctionDeclaration { body, .. } => {
            for inner in body {
                collect_stmt_hints(source, inner, interpreter, bounds, hints);
            }
        }
        Statement::Expression(expr) | Statement::Metadata { value: expr, .. } => {
            collect_expr_hints(source, expr, bounds, hints);
        }
        Statement::Return { value: Some(expr) } => {
            collect_expr_hints(source, expr, bounds, hints);
        }
        _ => {}
    }
}

fn collect_expr_hints(
    source: &str,
    expr: &SpannedExpression,
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    match &expr.node {
        Expression::PitchClassSet { classes } => {
            let pcs = PitchClassSet::from_u8_values(classes.clone());
            if let Some(label) = forte_label_for_pcs(&pcs) {
                push_hint(
                    source,
                    expr.span.end,
                    format!(": {label}"),
                    1,
                    bounds,
                    hints,
                );
            }
        }
        Expression::Set { elements } => {
            let mut classes = Vec::with_capacity(elements.len());
            let mut all_pcs = !elements.is_empty();
            for elem in elements {
                match &elem.node {
                    Expression::Literal(Literal::Pitch {
                        note, accidentals, ..
                    }) => {
                        if let Ok(pc) = PitchClass::from_note_name(note, *accidentals) {
                            classes.push(pc.0);
                        } else {
                            all_pcs = false;
                            break;
                        }
                    }
                    Expression::Literal(Literal::Number(n))
                        if n.fract() == 0.0 && (0.0..=11.0).contains(n) =>
                    {
                        classes.push(*n as u8);
                    }
                    _ => {
                        all_pcs = false;
                        break;
                    }
                }
            }
            if all_pcs {
                let pcs = PitchClassSet::from_u8_values(classes);
                if let Some(label) = forte_label_for_pcs(&pcs) {
                    push_hint(
                        source,
                        expr.span.end,
                        format!(": {label}"),
                        1,
                        bounds,
                        hints,
                    );
                }
            }
        }
        Expression::Binary { left, right, .. } | Expression::Pipe { left, right } => {
            collect_expr_hints(source, left, bounds, hints);
            collect_expr_hints(source, right, bounds, hints);
        }
        Expression::Unary { operand, .. } => collect_expr_hints(source, operand, bounds, hints),
        Expression::Call {
            callee,
            args,
            kwargs,
        } => {
            collect_expr_hints(source, callee, bounds, hints);
            for arg in args {
                collect_expr_hints(source, arg, bounds, hints);
            }
            for (_, val) in kwargs {
                collect_expr_hints(source, val, bounds, hints);
            }
        }
        Expression::List { elements } | Expression::Tuple { elements } => {
            for elem in elements {
                collect_expr_hints(source, elem, bounds, hints);
            }
        }
        Expression::Score { body, .. }
        | Expression::Movement { body, .. }
        | Expression::Part { body, .. }
        | Expression::Staff { body, .. }
        | Expression::Timeline { body } => collect_expr_hints(source, body, bounds, hints),
        Expression::Block { statements } => {
            let empty_interp = crate::Interpreter::new();
            for s in statements {
                collect_stmt_hints(source, s, &empty_interp, bounds, hints);
            }
        }
        _ => {}
    }
}

fn push_phrase_duration_hint(
    source: &str,
    span: &Span,
    items: &[crate::Value],
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    if items.is_empty()
        || !items
            .iter()
            .all(|v| matches!(v, crate::Value::MusicalEvent(_)))
    {
        return;
    }
    let mut total = Fraction::new(0, 1);
    for v in items {
        if let crate::Value::MusicalEvent(ev) = v {
            total += ev.total_duration();
        }
    }
    emit_duration_hint(source, span, total, bounds, hints);
}

fn push_single_event_duration_hint(
    source: &str,
    span: &Span,
    ev: &crate::core::MusicalEvent,
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    emit_duration_hint(source, span, ev.total_duration(), bounds, hints);
}

fn emit_duration_hint(
    source: &str,
    span: &Span,
    total: Fraction,
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    let beats_num = total.numerator * 4;
    let beats_den = total.denominator;
    let reduced = Fraction::new(beats_num, beats_den);
    let label = if reduced.denominator == 1 {
        format!(": {} beats", reduced.numerator)
    } else {
        format!(": {}/{} beats", reduced.numerator, reduced.denominator)
    };
    push_hint(source, span.end, label, 2, bounds, hints);
}

fn push_hint(
    source: &str,
    pos: Position,
    label: String,
    kind: u64,
    bounds: &Option<Range<usize>>,
    hints: &mut Vec<Value>,
) {
    let offset = parser_offset(source, pos);
    if let Some(range) = bounds {
        if offset < range.start || offset > range.end {
            return;
        }
    }
    let before = &source[..offset];
    let line_start = before.rfind('\n').map_or(0, |n| n + 1);
    hints.push(json!({
        "position": {
            "line": before.bytes().filter(|&b| b == b'\n').count(),
            "character": before[line_start..].encode_utf16().count(),
        },
        "label": label,
        "kind": kind,
        "paddingLeft": true,
    }));
}

fn find_declaration_range(source: &str, name: &str) -> Option<Range<usize>> {
    let tokens = crate::tokenize(source).ok()?;
    let mut index = 0;
    while index + 1 < tokens.len() {
        match &tokens[index].token_type {
            TokenType::Let | TokenType::Def => {
                if let TokenType::Identifier(ident) = &tokens[index + 1].token_type {
                    if ident == name {
                        return Some(span_byte_range(source, &tokens[index + 1].span));
                    }
                }
            }
            TokenType::Identifier(kw) if kw == "control" => {
                if let TokenType::Identifier(ident) = &tokens[index + 1].token_type {
                    if ident == name {
                        return Some(span_byte_range(source, &tokens[index + 1].span));
                    }
                }
            }
            TokenType::Part => {
                if let TokenType::String(part_name) = &tokens[index + 1].token_type {
                    if part_name == name {
                        return Some(span_byte_range(source, &tokens[index + 1].span));
                    }
                }
            }
            _ => {}
        }
        index += 1;
    }
    None
}

fn identifier_occurrences(source: &str, name: &str) -> Vec<Range<usize>> {
    if let Ok(tokens) = crate::tokenize(source) {
        let mut ranges = Vec::new();
        for token in tokens {
            if let TokenType::Identifier(ident) = token.token_type {
                if ident == name {
                    ranges.push(span_byte_range(source, &token.span));
                }
            }
        }
        return ranges;
    }
    let mut ranges = Vec::new();
    let comment_or_str: Vec<_> = syntax_spans(source)
        .into_iter()
        .filter(|s| matches!(s.kind, SyntaxKind::Comment | SyntaxKind::String))
        .collect();
    let bytes = source.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_' {
            let start = i;
            while i < bytes.len() && (bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_') {
                i += 1;
            }
            if &source[start..i] == name
                && !comment_or_str
                    .iter()
                    .any(|s| s.range.start <= start && start < s.range.end)
            {
                ranges.push(start..i);
            }
        } else {
            i += 1;
        }
    }
    ranges
}

fn identifier_at(source: &str, cursor: usize) -> Option<&str> {
    let word = |ch: char| ch.is_ascii_alphanumeric() || ch == '_';
    let before = source.get(..cursor)?;
    let start = before.trim_end_matches(word).len();
    let end = source.len() - source[cursor..].trim_start_matches(word).len();
    if start >= end || source[start..end].starts_with(|c: char| c.is_ascii_digit()) {
        return None;
    }
    if syntax_spans(source).iter().any(|span| {
        matches!(span.kind, SyntaxKind::Comment | SyntaxKind::String)
            && span.range.start <= cursor
            && cursor <= span.range.end
    }) {
        return None;
    }
    Some(&source[start..end])
}

fn span_byte_range(source: &str, span: &Span) -> Range<usize> {
    let start = parser_offset(source, span.start).min(source.len());
    let end = parser_offset(source, span.end).clamp(start, source.len());
    start..end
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
