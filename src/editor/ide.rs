//! IDE intelligence shared by Carmen Studio and the language server.

use crate::ast::{Expression, Literal, SpannedExpression, SpannedStatement, Statement};
use crate::common::fraction::Fraction;
use crate::core::{PitchClass, PitchClassSet};
use crate::errors::{Position, Span};
use crate::interpreter::builtins::{forte_label_for_pcs, search_functions};
use crate::lexer::{identifier_bindings, source_bindings, syntax_spans, SyntaxKind, TokenType};
use crate::project::ProjectSource;
use crate::EvaluationCancellation;
use serde_json::json;
use std::collections::{HashMap, HashSet};
use std::ops::Range;
use std::path::{Path, PathBuf};

const KEYWORDS: &[&str] = &[
    "let", "def", "fn", "score", "movement", "part", "staff", "timeline", "control", "include",
    "if", "else", "for", "while", "return",
];

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompletionItem {
    pub name: String,
    pub kind: &'static str,
    pub signature: Option<String>,
    pub summary: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DetailedCompletions {
    pub range: Range<usize>,
    pub items: Vec<CompletionItem>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SignatureHelp {
    pub name: String,
    pub signature: String,
    pub parameters: Vec<String>,
    pub active_parameter: usize,
    pub summary: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DefinitionTarget {
    pub file: Option<PathBuf>,
    pub range: Range<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InlayHint {
    pub offset: usize,
    pub label: String,
    pub kind: &'static str,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CodeAction {
    pub title: String,
    pub kind: &'static str,
    pub range: Range<usize>,
    pub replacement: String,
}

pub fn source_completions_detailed(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<DetailedCompletions> {
    let range = super::identifier_range(source, cursor)?;
    let prefix = source.get(range.start..cursor)?;
    let full_word = &source[range.clone()];
    let prefix_lower = prefix.to_ascii_lowercase();

    let mut seen = HashSet::new();
    let mut items = Vec::new();

    let mut push_item = |item: CompletionItem| {
        if item.name.to_ascii_lowercase().starts_with(&prefix_lower)
            && seen.insert(item.name.clone())
        {
            items.push(item);
        }
    };

    for name in source_bindings(source, Some(cursor)) {
        push_item(CompletionItem {
            name,
            kind: "binding",
            signature: None,
            summary: None,
        });
    }

    for name in project_names {
        push_item(CompletionItem {
            name,
            kind: "project",
            signature: None,
            summary: None,
        });
    }

    for help in search_functions("") {
        push_item(CompletionItem {
            name: help.name.to_owned(),
            kind: "function",
            signature: Some(help.signature()),
            summary: Some(help.summary.to_owned()),
        });
    }

    for &keyword in KEYWORDS {
        push_item(CompletionItem {
            name: keyword.to_owned(),
            kind: "keyword",
            signature: None,
            summary: None,
        });
    }

    if !full_word.is_empty() && items.len() == 1 && items[0].name == full_word {
        items.clear();
        return Some(DetailedCompletions { range, items });
    }

    items.sort_by(|a, b| {
        let a_exact_case = a.name.starts_with(prefix);
        let b_exact_case = b.name.starts_with(prefix);
        b_exact_case
            .cmp(&a_exact_case)
            .then_with(|| {
                a.name
                    .to_ascii_lowercase()
                    .cmp(&b.name.to_ascii_lowercase())
            })
            .then_with(|| a.name.cmp(&b.name))
    });
    items.truncate(60);

    Some(DetailedCompletions { range, items })
}

pub fn source_signature_help(source: &str, cursor: usize) -> Option<SignatureHelp> {
    signature_help_in_project(source, cursor, [])
}

pub(crate) fn signature_help_in_project(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<SignatureHelp> {
    let prefix = source.get(..cursor)?;
    let spans = syntax_spans(source);
    if spans.iter().any(|span| {
        span.kind == SyntaxKind::Comment && span.range.start < cursor && cursor <= span.range.end
    }) {
        return None;
    }

    let ignored: Vec<Range<usize>> = spans
        .into_iter()
        .filter(|span| matches!(span.kind, SyntaxKind::Comment | SyntaxKind::String))
        .map(|span| span.range)
        .collect();
    let is_ignored = |offset: usize| {
        let idx = ignored.partition_point(|range| range.start <= offset);
        idx > 0 && offset < ignored[idx - 1].end
    };

    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;
    let mut open_call: Option<(usize, crate::interpreter::builtins::FunctionHelp)> = None;

    for (idx, ch) in prefix.char_indices().rev() {
        if is_ignored(idx) {
            continue;
        }
        match ch {
            ')' => paren_depth += 1,
            ']' => bracket_depth += 1,
            '}' => brace_depth += 1,
            '[' => bracket_depth = bracket_depth.saturating_sub(1),
            '{' => brace_depth = brace_depth.saturating_sub(1),
            '(' => {
                if paren_depth > 0 {
                    paren_depth -= 1;
                } else if bracket_depth == 0 && brace_depth == 0 {
                    let before = prefix[..idx].trim_end();
                    let start = before
                        .trim_end_matches(|c: char| c.is_ascii_alphanumeric() || c == '_')
                        .len();
                    let ident = &before[start..];
                    if !ident.is_empty() && !ident.starts_with(|c: char| c.is_ascii_digit()) {
                        let (_, help) = super::source_hover(source, start, project_names)?;
                        open_call = Some((idx, help));
                        break;
                    }
                }
            }
            _ => {}
        }
    }

    let (open_paren, help) = open_call?;
    let parameters: Vec<String> = if help.parameters.trim().is_empty() {
        Vec::new()
    } else {
        help.parameters
            .split(',')
            .map(|p| p.trim().to_owned())
            .collect()
    };

    let mut depth = 0usize;
    let mut comma_count = 0usize;
    let mut last_arg_start = open_paren + 1;

    for (rel_idx, ch) in source[open_paren + 1..cursor].char_indices() {
        let abs_idx = open_paren + 1 + rel_idx;
        if is_ignored(abs_idx) {
            continue;
        }
        match ch {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                comma_count += 1;
                last_arg_start = abs_idx + 1;
            }
            _ => {}
        }
    }

    let mut active_parameter = comma_count;
    let current_arg = source[last_arg_start..cursor].trim_start();
    if let Some(kw_name) = leading_kwarg_name(current_arg) {
        if let Some(idx) = parameters.iter().position(|param| {
            let clean = param
                .split('=')
                .next()
                .unwrap_or(param)
                .trim()
                .trim_end_matches(['?', '*', ':']);
            clean == kw_name
        }) {
            active_parameter = idx;
        }
    }

    if parameters.is_empty() {
        active_parameter = 0;
    } else {
        active_parameter = active_parameter.min(parameters.len() - 1);
    }

    Some(SignatureHelp {
        name: help.name.to_owned(),
        signature: help.signature(),
        parameters,
        active_parameter,
        summary: help.summary.to_owned(),
    })
}

fn leading_kwarg_name(arg: &str) -> Option<&str> {
    let ident_len = arg
        .bytes()
        .take_while(|b| b.is_ascii_alphanumeric() || *b == b'_')
        .count();
    if ident_len == 0 {
        return None;
    }
    let name = &arg[..ident_len];
    if name.starts_with(|c: char| c.is_ascii_digit()) {
        return None;
    }
    let rest = arg[ident_len..].trim_start_matches([' ', '\t']);
    if rest.starts_with('=') && !rest.starts_with("==") {
        Some(name)
    } else {
        None
    }
}

pub fn source_definition(
    source: &str,
    cursor: usize,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
) -> Option<DefinitionTarget> {
    let entry = entry.filter(|_| source.contains("include"));
    if let Some(path) = include_path_at_cursor(source, cursor, entry) {
        return Some(DefinitionTarget {
            file: Some(path),
            range: 0..0,
        });
    }

    let mut target = None;
    visit_references(
        source,
        cursor,
        entry,
        drafts,
        |file, text, span, declaration| {
            if declaration {
                target = Some(DefinitionTarget {
                    file: file.map(Path::to_owned),
                    range: span_byte_range(text, &span),
                });
            }
        },
    );
    target
}

pub fn source_inlay_hints(
    source: &str,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
) -> Vec<InlayHint> {
    inlay_hints(source, entry, drafts, None)
}

fn inlay_hints(
    source: &str,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
    signal: Option<&EvaluationCancellation>,
) -> Vec<InlayHint> {
    let cancelled = || signal.is_some_and(EvaluationCancellation::is_cancelled);
    if cancelled() {
        return Vec::new();
    }
    let mut interpreter = crate::Interpreter::new();
    if let Some(signal) = signal {
        interpreter = interpreter.with_cancellation(signal.clone());
    }
    let statements = if !source.contains("include") {
        let Ok(prog) = crate::parse(source) else {
            return Vec::new();
        };
        let _ = interpreter.interpret(&prog);
        prog.statements
    } else {
        let Ok(statements) = super::entry_statements(source) else {
            return Vec::new();
        };
        if let Some(entry_path) = entry.filter(|_| !cancelled()) {
            if let Ok(project) =
                ProjectSource::expand_with_drafts(entry_path, source.to_owned(), drafts)
            {
                if cancelled() {
                    return Vec::new();
                }
                if let Ok(prog) = crate::parse(&project.source) {
                    let _ = interpreter.interpret(&prog);
                }
            }
        }
        statements
    };

    let mut hints = Vec::new();
    for stmt in &statements {
        // Ordinary runtime errors retain earlier bindings; cancelled drafts must not.
        if cancelled() {
            return Vec::new();
        }
        collect_stmt_hints(source, stmt, &interpreter, &mut hints);
    }
    hints.sort_by_key(|hint| hint.offset);
    hints
}

pub fn source_code_actions(
    source: &str,
    selection: Range<usize>,
    diagnostic_message: Option<&str>,
) -> Vec<CodeAction> {
    let mut actions = Vec::new();

    if let Some(msg) = diagnostic_message {
        let msg_lower = msg.to_ascii_lowercase();
        let is_cross_file = msg
            .split_once(':')
            .is_some_and(|(prefix, _)| prefix.ends_with(".carmen"));
        if !is_cross_file
            && (msg.contains("';'")
                || msg.contains("Expected ';'")
                || msg_lower.contains("semicolon"))
        {
            let mut target_pos = clamp_char_boundary(source, selection.start);
            let mut line_start = source[..target_pos].rfind('\n').map_or(0, |n| n + 1);
            if source[line_start..target_pos].trim().is_empty() {
                let mut cursor = line_start;
                while cursor > 0 {
                    let prev_end = cursor - 1;
                    let prev_start = source[..prev_end].rfind('\n').map_or(0, |n| n + 1);
                    let code_end = line_code_end(source, prev_start);
                    if code_end > prev_start {
                        target_pos = prev_start;
                        line_start = prev_start;
                        break;
                    }
                    cursor = prev_start;
                }
            }
            let insert_at = line_code_end(source, target_pos);
            if !source[line_start..insert_at].ends_with(';') {
                actions.push(CodeAction {
                    title: "Insert missing ';'".to_owned(),
                    kind: "quickfix",
                    range: insert_at..insert_at,
                    replacement: ";".to_owned(),
                });
            }
        }

        if msg.contains("Undefined") || msg.contains("Unknown") || msg.contains("not defined") {
            if let Some((bad, bad_range)) = extract_bad_identifier(source, &selection, msg) {
                let mut candidates: Vec<String> = search_functions("")
                    .into_iter()
                    .map(|help| help.name.to_owned())
                    .chain(source_bindings(source, Some(bad_range.start)))
                    .collect();
                candidates.sort_unstable();
                candidates.dedup();

                let mut scored: Vec<(usize, String)> = candidates
                    .into_iter()
                    .filter(|cand| cand != &bad)
                    .filter_map(|cand| {
                        let dist = levenshtein(&bad, &cand);
                        (dist <= 2).then_some((dist, cand))
                    })
                    .collect();
                scored.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.cmp(&b.1)));
                for (_, cand) in scored.into_iter().take(2) {
                    actions.push(CodeAction {
                        title: format!("Replace '{bad}' with '{cand}'"),
                        kind: "quickfix",
                        range: bad_range.clone(),
                        replacement: cand,
                    });
                }
            }
        }
    }

    if selection.start < selection.end && selection.end <= source.len() {
        if let Some(slice) = source.get(selection.start..selection.end) {
            let selected = slice.trim();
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
                    actions.push(CodeAction {
                        title: title.to_owned(),
                        kind: "refactor.rewrite",
                        range: selection.clone(),
                        replacement: wrapped,
                    });
                }
            }
        }
    }

    if let Ok(formatted) = super::format_source(source) {
        if formatted != source {
            actions.push(CodeAction {
                title: "Format score".to_owned(),
                kind: "source.formatDocument",
                range: 0..source.len(),
                replacement: formatted,
            });
        }
    }

    actions
}

// --- JSON serialization helpers for C FFI (UTF-16 ranges/offsets) ---

pub fn source_completions_detailed_json(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<String> {
    let cursor = clamp_char_boundary(source, cursor);
    let detailed = source_completions_detailed(source, cursor, project_names)?;
    let (start, length) = utf16_range(source, &detailed.range);
    let items: Vec<_> = detailed
        .items
        .into_iter()
        .map(|item| {
            json!({
                "name": item.name,
                "kind": item.kind,
                "signature": item.signature,
                "summary": item.summary,
            })
        })
        .collect();
    Some(
        json!({
            "start": start,
            "length": length,
            "items": items,
        })
        .to_string(),
    )
}

pub fn source_signature_help_json(source: &str, cursor: usize) -> Option<String> {
    let cursor = clamp_char_boundary(source, cursor);
    let help = source_signature_help(source, cursor)?;
    Some(
        json!({
            "name": help.name,
            "signature": help.signature,
            "parameters": help.parameters,
            "activeParameter": help.active_parameter,
            "summary": help.summary,
        })
        .to_string(),
    )
}

pub fn source_definition_json(
    source: &str,
    cursor: usize,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
) -> Option<String> {
    let cursor = clamp_char_boundary(source, cursor);
    let target = source_definition(source, cursor, entry, drafts)?;
    let (start, length) = match &target.file {
        Some(path) => {
            if target.range == (0..0) {
                (0, 0)
            } else if let Some(text) = read_target_text(path, drafts) {
                utf16_range(&text, &target.range)
            } else {
                (0, 0)
            }
        }
        None => utf16_range(source, &target.range),
    };
    Some(
        json!({
            "file": target.file.as_ref().map(|p| p.to_string_lossy().into_owned()),
            "start": start,
            "length": length,
        })
        .to_string(),
    )
}

pub fn source_inlay_hints_json(
    source: &str,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
) -> String {
    source_inlay_hints_json_cancellable(source, entry, drafts, None)
}

/// Like [`source_inlay_hints_json`], returning an empty array on cancellation.
pub fn source_inlay_hints_json_cancellable(
    source: &str,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
    signal: Option<&EvaluationCancellation>,
) -> String {
    let hints = inlay_hints(source, entry, drafts, signal);
    let mut byte_cursor = 0usize;
    let mut utf16_cursor = 0usize;
    let mut out = Vec::with_capacity(hints.len());
    for hint in hints {
        if signal.is_some_and(EvaluationCancellation::is_cancelled) {
            return "[]".into();
        }
        let offset = clamp_char_boundary(source, hint.offset);
        if offset >= byte_cursor {
            utf16_cursor += source[byte_cursor..offset].encode_utf16().count();
            byte_cursor = offset;
        } else {
            utf16_cursor = source[..offset].encode_utf16().count();
            byte_cursor = offset;
        }
        out.push(json!({
            "offset": utf16_cursor,
            "label": hint.label,
            "kind": hint.kind,
        }));
    }
    serde_json::Value::Array(out).to_string()
}

pub fn source_code_actions_json(
    source: &str,
    selection: Range<usize>,
    diagnostic_message: Option<&str>,
) -> String {
    let start = clamp_char_boundary(source, selection.start);
    let end = clamp_char_boundary(source, selection.end).max(start);
    let actions = source_code_actions(source, start..end, diagnostic_message);
    let out: Vec<_> = actions
        .into_iter()
        .map(|action| {
            let (utf16_start, utf16_length) = utf16_range(source, &action.range);
            json!({
                "title": action.title,
                "kind": action.kind,
                "start": utf16_start,
                "length": utf16_length,
                "replacement": action.replacement,
            })
        })
        .collect();
    serde_json::Value::Array(out).to_string()
}

// --- Shared helpers for LSP and IDE ---

fn include_path_at_cursor(source: &str, cursor: usize, entry: Option<&Path>) -> Option<PathBuf> {
    let base_dir = entry?.parent()?;
    let root = base_dir.canonicalize().ok()?;
    let tokens = crate::lexer::draft_tokens(source);
    for pair in tokens.windows(2) {
        if matches!(&pair[0].token_type, TokenType::Identifier(kw) if kw == "include") {
            if let TokenType::String(rel) = &pair[1].token_type {
                if rel.is_empty() || Path::new(rel).is_absolute() {
                    continue;
                }
                let start = parser_offset(source, pair[1].span.start);
                let end = parser_offset(source, pair[1].span.end).max(start);
                if cursor >= start && cursor <= end {
                    let canon = base_dir.join(rel).canonicalize().ok()?;
                    if canon.starts_with(&root) {
                        return Some(canon);
                    }
                }
            }
        }
    }
    None
}

/// Resolve in evaluation order, then map locations back to the original drafts.
pub(crate) fn visit_references(
    source: &str,
    cursor: usize,
    entry: Option<&Path>,
    drafts: &HashMap<PathBuf, String>,
    mut visit: impl FnMut(Option<&Path>, &str, Span, bool),
) {
    let Some(name) = identifier_at(source, cursor) else {
        return;
    };
    let project = entry
        .filter(|_| source.contains("include"))
        .and_then(|path| ProjectSource::for_navigation(path, source.to_owned(), drafts));
    let expanded = project.as_ref().map_or(source, |p| p.source.as_str());
    let origin = |line| {
        if let Some(project) = &project {
            let (path, text, line, entry) = project.line_origin(line);
            ((!entry).then_some(path), text, line)
        } else {
            (None, source, line)
        }
    };
    let prefix = &source[..cursor];
    let line = prefix.bytes().filter(|&b| b == b'\n').count() + 1;
    let column = prefix.rsplit('\n').next().unwrap().chars().count() + 1;
    let occurrences = identifier_bindings(expanded, name);
    let Some(&(_, target)) = occurrences.iter().find(|(span, _)| {
        let (file, _, local_line) = origin(span.start.line);
        file.is_none()
            && local_line == line
            && (span.start.column..=span.end.column).contains(&column)
    }) else {
        return;
    };
    for (mut span, binding) in occurrences {
        if binding == target {
            let declaration = Some(span) == target;
            let (file, text, local_line) = origin(span.start.line);
            span.start.line = local_line;
            span.end.line = local_line;
            visit(file, text, span, declaration);
        }
    }
}

fn identifier_at(source: &str, cursor: usize) -> Option<&str> {
    super::identifier_range(source, cursor)
        .filter(|r| !r.is_empty())
        .map(|r| &source[r])
}

pub(crate) fn span_byte_range(source: &str, span: &Span) -> Range<usize> {
    let start = parser_offset(source, span.start).min(source.len());
    let end = parser_offset(source, span.end).clamp(start, source.len());
    start..end
}

pub(crate) fn parser_offset(source: &str, position: Position) -> usize {
    let target_line = position.line.saturating_sub(1);
    let mut start = 0usize;
    let mut lines = source.split_inclusive('\n');
    for _ in 0..target_line {
        let Some(prev) = lines.next() else {
            return source.len();
        };
        if !prev.ends_with('\n') {
            return source.len();
        }
        start += prev.len();
    }
    let text = source[start..].split('\n').next().unwrap_or("");
    start
        + text
            .char_indices()
            .nth(position.column.saturating_sub(1))
            .map_or(text.len(), |(offset, _)| offset)
}

fn read_target_text(path: &Path, drafts: &HashMap<PathBuf, String>) -> Option<String> {
    if let Some(text) = drafts.get(path) {
        return Some(text.clone());
    }
    if let Ok(canon) = path.canonicalize() {
        if let Some(text) = drafts.get(&canon) {
            return Some(text.clone());
        }
        for (key, value) in drafts {
            if key.canonicalize().ok().as_ref() == Some(&canon) {
                return Some(value.clone());
            }
        }
    }
    std::fs::read_to_string(path).ok()
}

fn utf16_range(source: &str, range: &Range<usize>) -> (usize, usize) {
    let start = clamp_char_boundary(source, range.start);
    let end = clamp_char_boundary(source, range.end).max(start);
    let utf16_start = source[..start].encode_utf16().count();
    let utf16_len = source[start..end].encode_utf16().count();
    (utf16_start, utf16_len)
}

fn clamp_char_boundary(source: &str, offset: usize) -> usize {
    let mut pos = offset.min(source.len());
    while pos > 0 && !source.is_char_boundary(pos) {
        pos -= 1;
    }
    pos
}

fn line_code_end(source: &str, pos: usize) -> usize {
    let line_start = source[..pos].rfind('\n').map_or(0, |n| n + 1);
    let raw_line_end = source[pos..].find('\n').map_or(source.len(), |n| pos + n);
    let line_end = if raw_line_end > line_start && source.as_bytes()[raw_line_end - 1] == b'\r' {
        raw_line_end - 1
    } else {
        raw_line_end
    };

    let bytes = source.as_bytes();
    let mut i = line_start;
    let mut in_string = false;
    let mut escaped = false;
    let mut code_end = line_end;
    while i < line_end {
        let b = bytes[i];
        if in_string {
            if escaped {
                escaped = false;
            } else if b == b'\\' {
                escaped = true;
            } else if b == b'"' {
                in_string = false;
            }
        } else if b == b'"' {
            in_string = true;
        } else if b == b'/' && i + 1 < line_end && bytes[i + 1] == b'/' {
            code_end = i;
            break;
        }
        i += 1;
    }

    let trimmed = source[line_start..code_end].trim_end_matches([' ', '\t']);
    line_start + trimmed.len()
}

fn extract_bad_identifier(
    source: &str,
    selection: &Range<usize>,
    msg: &str,
) -> Option<(String, Range<usize>)> {
    let mut bad: Option<String> = None;
    for delim in ['`', '\'', '"'] {
        if let Some(first) = msg.find(delim) {
            let rest = &msg[first + delim.len_utf8()..];
            if let Some(second) = rest.find(delim) {
                let candidate = rest[..second].trim();
                if is_valid_ident(candidate) {
                    bad = Some(candidate.to_owned());
                    break;
                }
            }
        }
    }

    if bad.is_none() {
        let sel_start = clamp_char_boundary(source, selection.start);
        if let Some(ident) = identifier_at(source, sel_start) {
            bad = Some(ident.to_owned());
        } else if let Some(after_colon) = msg.rsplit(':').next() {
            let cand = after_colon
                .trim()
                .trim_matches(|c: char| !c.is_ascii_alphanumeric() && c != '_');
            if is_valid_ident(cand) {
                bad = Some(cand.to_owned());
            }
        }
    }

    let bad = bad?;
    let sel_start = clamp_char_boundary(source, selection.start);
    let sel_end = clamp_char_boundary(source, selection.end);
    if sel_start < sel_end && source[sel_start..sel_end] == *bad {
        return Some((bad, sel_start..sel_end));
    }
    if let Some(range) = super::identifier_range(source, sel_start) {
        if source[range.clone()] == *bad {
            return Some((bad, range));
        }
    }
    let best = identifier_bindings(source, &bad)
        .into_iter()
        .map(|(span, _)| span_byte_range(source, &span))
        .filter(|range| source[range.clone()] == bad)
        .min_by_key(|r| r.start.abs_diff(sel_start))?;
    Some((bad, best))
}

fn is_valid_ident(s: &str) -> bool {
    !s.is_empty()
        && !s.starts_with(|c: char| c.is_ascii_digit())
        && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
}

fn levenshtein(a: &str, b: &str) -> usize {
    let a_chars: Vec<char> = a.chars().collect();
    let b_chars: Vec<char> = b.chars().collect();
    if a_chars.is_empty() {
        return b_chars.len();
    }
    if b_chars.is_empty() {
        return a_chars.len();
    }
    let mut prev: Vec<usize> = (0..=b_chars.len()).collect();
    let mut curr = vec![0; b_chars.len() + 1];
    for (i, &ca) in a_chars.iter().enumerate() {
        curr[0] = i + 1;
        for (j, &cb) in b_chars.iter().enumerate() {
            let cost = usize::from(ca != cb);
            curr[j + 1] = (prev[j + 1] + 1).min(curr[j] + 1).min(prev[j] + cost);
        }
        std::mem::swap(&mut prev, &mut curr);
    }
    prev[b_chars.len()]
}

fn collect_stmt_hints(
    source: &str,
    stmt: &SpannedStatement,
    interpreter: &crate::Interpreter,
    hints: &mut Vec<InlayHint>,
) {
    match &stmt.node {
        Statement::VariableDeclaration { name, value } => {
            collect_expr_hints(source, value, hints);
            if !matches!(
                value.node,
                Expression::PitchClassSet { .. } | Expression::Set { .. }
            ) {
                match interpreter.get_variable(name) {
                    Some(crate::Value::List(items)) => {
                        push_phrase_duration_hint(source, &value.span, &items, hints);
                    }
                    Some(crate::Value::MusicalEvent(ev)) => {
                        push_single_event_duration_hint(source, &value.span, &ev, hints);
                    }
                    _ => {}
                }
            }
        }
        Statement::FunctionDeclaration { body, .. } => {
            let empty_interp = crate::Interpreter::new();
            for inner in body {
                collect_stmt_hints(source, inner, &empty_interp, hints);
            }
        }
        Statement::Expression(expr) | Statement::Metadata { value: expr, .. } => {
            collect_expr_hints(source, expr, hints);
        }
        Statement::Return { value: Some(expr) } => {
            collect_expr_hints(source, expr, hints);
        }
        _ => {}
    }
}

fn collect_expr_hints(source: &str, expr: &SpannedExpression, hints: &mut Vec<InlayHint>) {
    match &expr.node {
        Expression::PitchClassSet { classes } => {
            let pcs = PitchClassSet::from_u8_values(classes.clone());
            if let Some(label) = forte_label_for_pcs(&pcs) {
                hints.push(InlayHint {
                    offset: parser_offset(source, expr.span.end).min(source.len()),
                    label: format!(": {label}"),
                    kind: "forte",
                });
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
                    hints.push(InlayHint {
                        offset: parser_offset(source, expr.span.end).min(source.len()),
                        label: format!(": {label}"),
                        kind: "forte",
                    });
                }
            }
        }
        Expression::Binary { left, right, .. } | Expression::Pipe { left, right } => {
            collect_expr_hints(source, left, hints);
            collect_expr_hints(source, right, hints);
        }
        Expression::Unary { operand, .. } => collect_expr_hints(source, operand, hints),
        Expression::Call {
            callee,
            args,
            kwargs,
        } => {
            collect_expr_hints(source, callee, hints);
            for arg in args {
                collect_expr_hints(source, arg, hints);
            }
            for (_, val) in kwargs {
                collect_expr_hints(source, val, hints);
            }
        }
        Expression::List { elements } | Expression::Tuple { elements } => {
            for elem in elements {
                collect_expr_hints(source, elem, hints);
            }
        }
        Expression::Score { body, .. }
        | Expression::Movement { body, .. }
        | Expression::Part { body, .. }
        | Expression::Staff { body, .. }
        | Expression::Timeline { body } => collect_expr_hints(source, body, hints),
        Expression::Block { statements } => {
            let empty_interp = crate::Interpreter::new();
            for s in statements {
                collect_stmt_hints(source, s, &empty_interp, hints);
            }
        }
        _ => {}
    }
}

fn push_phrase_duration_hint(
    source: &str,
    span: &Span,
    items: &[crate::Value],
    hints: &mut Vec<InlayHint>,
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
    emit_duration_hint(source, span, total, hints);
}

fn push_single_event_duration_hint(
    source: &str,
    span: &Span,
    ev: &crate::core::MusicalEvent,
    hints: &mut Vec<InlayHint>,
) {
    emit_duration_hint(source, span, ev.total_duration(), hints);
}

fn emit_duration_hint(source: &str, span: &Span, total: Fraction, hints: &mut Vec<InlayHint>) {
    let beats_num = total.numerator * 4;
    let beats_den = total.denominator;
    let reduced = Fraction::new(beats_num, beats_den);
    let label = if reduced.denominator == 1 {
        format!(": {} beats", reduced.numerator)
    } else {
        format!(": {}/{} beats", reduced.numerator, reduced.denominator)
    };
    hints.push(InlayHint {
        offset: parser_offset(source, span.end).min(source.len()),
        label,
        kind: "duration",
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn completions_detailed_ranks_exact_case_and_dedups() {
        let src = "let transpose_local = 1;\nlet x = tr";
        let result = source_completions_detailed(src, src.len(), vec!["trumpet".into()]).unwrap();
        assert_eq!(result.range, (src.len() - 2)..src.len());
        assert!(result
            .items
            .iter()
            .any(|i| i.name == "transpose_local" && i.kind == "binding"));
        assert!(result
            .items
            .iter()
            .any(|i| i.name == "transpose" && i.kind == "function" && i.signature.is_some()));
        assert!(result
            .items
            .iter()
            .any(|i| i.name == "trumpet" && i.kind == "project"));

        let complete_src = "let xyz = 1;\nxyz";
        let exact = source_completions_detailed(complete_src, complete_src.len(), []).unwrap();
        assert!(exact.items.is_empty());
    }

    #[test]
    fn completions_detailed_case_insensitive_and_keyword_dedup() {
        let src = "let sc = 1;\nSC";
        let result = source_completions_detailed(src, src.len(), []).unwrap();
        assert!(result
            .items
            .iter()
            .any(|i| i.name == "score" && i.kind == "keyword"));
        assert!(result
            .items
            .iter()
            .any(|i| i.name == "scale" && i.kind == "function"));
        // Case-insensitive match with exact-case priority
        let src2 = "let Scale = 1;\nSc";
        let res2 = source_completions_detailed(src2, src2.len(), []).unwrap();
        let scale_pos = res2.items.iter().position(|i| i.name == "Scale").unwrap();
        let lower_pos = res2.items.iter().position(|i| i.name == "scale").unwrap();
        assert!(scale_pos < lower_pos);
    }

    #[test]
    fn signature_help_counts_commas_ignores_strings_and_matches_kwargs() {
        let src = "chord(c4, \"maj7\", ";
        let sig = source_signature_help(src, src.len()).unwrap();
        assert_eq!(sig.name, "chord");
        assert_eq!(sig.active_parameter, 2);

        let nested = "transpose(scale(c4, \"dorian\"), 5";
        let sig2 = source_signature_help(nested, nested.len()).unwrap();
        assert_eq!(sig2.name, "transpose");
        assert_eq!(sig2.active_parameter, 1);

        let kw = "chord(c4, drop=";
        let sig3 = source_signature_help(kw, kw.len()).unwrap();
        assert_eq!(sig3.name, "chord");
        assert_eq!(sig3.active_parameter, 3);

        let shadowed = "def transform(chord) { chord(c4, ";
        assert!(source_signature_help(shadowed, shadowed.len()).is_none());
        assert!(signature_help_in_project(kw, kw.len(), ["chord".into()]).is_none());
    }

    #[test]
    fn definitions_follow_initializers_loops_lambdas_and_rebindings() {
        let source = concat!(
            "let motif = [c4];\n",
            "for (motif in motif) { let motif = motif; motif; };\n",
            "map(motif, fn(motif) => motif);\n",
            "let motif = motif; motif;\n",
        );
        let offsets: Vec<_> = source.match_indices("motif").map(|(i, _)| i).collect();
        for (i, expected) in [0, 1, 0, 3, 1, 3, 0, 7, 7, 9, 0, 9].into_iter().enumerate() {
            let target = source_definition(source, offsets[i], None, &HashMap::new()).unwrap();
            assert_eq!(target.range.start, offsets[expected], "occurrence {i}");
        }
        let source = "part \"Flute\" { 1/4 c4; }; Flute;";
        let target = source_definition(
            source,
            source.rfind("Flute").unwrap(),
            None,
            &HashMap::new(),
        )
        .unwrap();
        assert_eq!(&source[target.range], "\"Flute\"");
    }

    #[test]
    fn definition_finds_local_and_included_declarations() {
        let src = "let motif = 1/4 [c4, e4];\ntranspose(motif, 2);";
        let cursor = src.rfind("motif").unwrap() + 2;
        let target = source_definition(src, cursor, None, &HashMap::new()).unwrap();
        assert!(target.file.is_none());
        assert_eq!(&src[target.range], "motif");

        let temp = std::env::temp_dir().join(format!("carmen-ide-test-{}", std::process::id()));
        std::fs::create_dir_all(&temp).unwrap();
        let temp = temp.canonicalize().unwrap();
        let entry = temp.join("main.carmen");
        let inc = temp.join("defs.carmen");
        std::fs::write(&inc, "let shared_theme = 1/4 c4;\n").unwrap();
        let entry_src = "include \"defs.carmen\";\nshared_theme;";
        std::fs::write(&entry, entry_src).unwrap();

        let inc_cursor = entry_src.find("defs.carmen").unwrap() + 2;
        let inc_target =
            source_definition(entry_src, inc_cursor, Some(&entry), &HashMap::new()).unwrap();
        assert_eq!(inc_target.file.as_deref(), Some(inc.as_path()));
        assert_eq!(inc_target.range, 0..0);

        let sym_cursor = entry_src.rfind("shared_theme").unwrap() + 2;
        let sym_target =
            source_definition(entry_src, sym_cursor, Some(&entry), &HashMap::new()).unwrap();
        assert!(sym_target
            .file
            .as_ref()
            .is_some_and(|p| p.ends_with("defs.carmen")));
        assert_eq!(sym_target.range, 4..16);

        let draft = "def local(shared_theme) { shared_theme; };\nlet shared_theme = c4;\n";
        let drafts = HashMap::from([(inc.clone(), draft.to_owned())]);
        let source = "include \"defs.carmen\";\nlet shared_theme = shared_theme; shared_theme;";
        let rhs = source.find("= shared_theme").unwrap() + 2;
        let target = source_definition(source, rhs, Some(&entry), &drafts).unwrap();
        assert_eq!(target.file.as_ref(), Some(&inc));
        assert_eq!(target.range.start, draft.rfind("shared_theme").unwrap());
        let last = source.rfind("shared_theme").unwrap();
        let target = source_definition(source, last, Some(&entry), &drafts).unwrap();
        assert_eq!(target.file, None);
        assert_eq!(target.range.start, source.find("shared_theme").unwrap());

        let _ = std::fs::remove_dir_all(&temp);
    }

    #[test]
    fn navigation_keeps_valid_nested_drafts_but_never_resolves_outside_the_entry_folder() {
        let entry = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/return-project/Return.carmen");
        let root = entry.parent().unwrap().canonicalize().unwrap();
        let phrases = root.join("Material/Phrases.carmen");
        let outside = root
            .join("../workspace/gesture-study.carmen")
            .canonicalize()
            .unwrap();
        let drafts = HashMap::from([
            (
                root.join("Material/Sections.carmen"),
                "include \"Missing.carmen\";\ninclude \"Phrases.carmen\";\n".to_owned(),
            ),
            (phrases.clone(), "let theme = d4;".to_owned()),
            (outside, "let forbidden = f4;".to_owned()),
        ]);
        let source = concat!(
            "include \"Material/Sections.carmen\";\n",
            "include \"../workspace/gesture-study.carmen\";\n",
            "let solo = theme;\nforbidden;\n",
            "include \"unfinished",
        );
        let definition =
            |name| source_definition(source, source.find(name).unwrap(), Some(&entry), &drafts);
        assert_eq!(
            definition("Sections.carmen").unwrap().file,
            Some(root.join("Material/Sections.carmen"))
        );
        assert_eq!(definition("theme").unwrap().file, Some(phrases));
        assert!(definition("gesture-study").is_none());
        assert!(definition("forbidden").is_none());
    }

    #[test]
    fn inlay_hints_emit_forte_and_duration() {
        let src = "let pcs = {c4, e4, g4};\nlet phrase = 1/4 [c4, e4];\n";
        let hints = source_inlay_hints(src, None, &HashMap::new());
        assert!(hints
            .iter()
            .any(|h| h.kind == "forte" && h.label == ": 3-11"));
        assert!(hints
            .iter()
            .any(|h| h.kind == "duration" && h.label == ": 2 beats"));

        let broken = "let x = [";
        assert!(source_inlay_hints(broken, None, &HashMap::new()).is_empty());
    }

    #[test]
    fn code_actions_provide_quickfixes_refactors_and_format() {
        let semi_src = "let x = 1/4 c4 // hi\n";
        let semi_actions =
            source_code_actions(semi_src, 5..5, Some("Expected ';' after statement"));
        let fix = semi_actions
            .iter()
            .find(|a| a.title == "Insert missing ';'")
            .unwrap();
        assert_eq!(fix.kind, "quickfix");
        assert_eq!(fix.range, 14..14);
        assert_eq!(fix.replacement, ";");

        let typo_src = "let theme = 1/4 [c4];\ntranspse(theme, 2);";
        let bad_start = typo_src.find("transpse").unwrap();
        let typo_actions = source_code_actions(
            typo_src,
            bad_start..bad_start,
            Some("Undefined variable 'transpse'"),
        );
        let replace = typo_actions
            .iter()
            .find(|a| a.title == "Replace 'transpse' with 'transpose'")
            .unwrap();
        assert_eq!(replace.range, bad_start..(bad_start + "transpse".len()));
        assert_eq!(replace.replacement, "transpose");

        let wrap_src = "  let motif = 1/4 [c4, e4];\n";
        let sel_start = wrap_src.find("1/4 [c4, e4]").unwrap();
        let wrap_actions = source_code_actions(wrap_src, sel_start..(sel_start + 12), None);
        assert!(wrap_actions
            .iter()
            .any(|a| a.title == "Wrap with transpose(..., 2)" && a.kind == "refactor.rewrite"));
        assert!(wrap_actions
            .iter()
            .any(|a| a.title == "Format score" && a.kind == "source.formatDocument"));

        // Real parser error on multiline input missing semicolon on the previous line.
        let multi_src = "let x = 1/4 c4\nlet y = 1/4 e4;";
        let err = crate::parse(multi_src).unwrap_err();
        let err_offset = parser_offset(multi_src, err.span.start);
        let multi_actions = source_code_actions(
            multi_src,
            err_offset..err_offset,
            Some(&err.source.to_string()),
        );
        let multi_fix = multi_actions
            .iter()
            .find(|a| a.title == "Insert missing ';'")
            .unwrap();
        assert_eq!(multi_fix.range, 14..14);
        assert_eq!(multi_fix.replacement, ";");

        // Skip quickfix when the previous code line already ends with ';' or diagnostic is cross-file.
        let already_semi = "let x = 1/4 c4;\nlet y = 1/4 e4;";
        let line2_pos = already_semi.find("let y").unwrap();
        assert!(
            source_code_actions(already_semi, line2_pos..line2_pos, Some("Expected ';'"))
                .iter()
                .all(|a| a.title != "Insert missing ';'")
        );
        assert!(source_code_actions(
            multi_src,
            err_offset..err_offset,
            Some("other.carmen:1:1: Expected ';'")
        )
        .iter()
        .all(|a| a.title != "Insert missing ';'"));
    }

    #[test]
    fn json_helpers_convert_utf8_and_utf16_accurately() {
        // Multi-byte / surrogate-pair character (𝄞 is 4 UTF-8 bytes, 2 UTF-16 code units)
        let draft_src = "let label = \"𝄞\";\nlet motif = 1/4 [c4, e4];\ntranspose(mo";
        let cursor = draft_src.len();
        let comp_json = source_completions_detailed_json(draft_src, cursor, []).unwrap();
        let comp: serde_json::Value = serde_json::from_str(&comp_json).unwrap();
        let expected_start = draft_src[..(draft_src.len() - 2)].encode_utf16().count();
        assert_eq!(comp["start"], expected_start);
        assert_eq!(comp["length"], 2);
        assert!(comp["items"]
            .as_array()
            .unwrap()
            .iter()
            .any(|i| i["name"] == "motif"));

        let valid_src = "let label = \"𝄞\";\nlet motif = 1/4 [c4, e4];\n";
        let hints_json = source_inlay_hints_json(valid_src, None, &HashMap::new());
        let hints: Vec<serde_json::Value> = serde_json::from_str(&hints_json).unwrap();
        let expected_offset = "let label = \"𝄞\";\nlet motif = 1/4 [c4, e4]"
            .encode_utf16()
            .count();
        assert!(hints.iter().any(|h| {
            h["label"] == ": 2 beats" && h["kind"] == "duration" && h["offset"] == expected_offset
        }));
    }
}
