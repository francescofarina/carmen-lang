//! Comment-preserving source formatter for Carmen files.

use crate::errors::Result;
use crate::lexer::{syntax_spans, SyntaxKind};

/// Format valid Carmen source code while preserving comments, strings, and line groupings.
pub fn format_source(source: &str) -> Result<String> {
    crate::editor::entry_statements(source)?;
    let mut out_lines = Vec::new();
    let mut depth = 0usize;
    let mut in_block_comment = false;
    let mut prev_blank = true; // trims leading blank lines

    for raw in logical_lines(source) {
        let trimmed_end = raw.trim_end_matches([' ', '\t']);
        if in_block_comment {
            let trimmed_start = trimmed_end.trim_start_matches([' ', '\t']);
            if trimmed_start.is_empty() {
                if !prev_blank {
                    out_lines.push(String::new());
                    prev_blank = true;
                }
            } else {
                let indent = "    ".repeat(depth);
                out_lines.push(format!("{indent} {trimmed_start}"));
                prev_blank = false;
            }
            in_block_comment = scan_block_comment_only(trimmed_end);
            continue;
        }

        let content = trimmed_end.trim_start_matches([' ', '\t']);
        if content.is_empty() {
            if !prev_blank {
                out_lines.push(String::new());
                prev_blank = true;
            }
            continue;
        }

        let leading_closers = count_leading_closers(content);
        let indent_depth = depth.saturating_sub(leading_closers);
        let formatted_content = normalize_line_spacing(content, &mut in_block_comment, &mut depth);

        let indent = "    ".repeat(indent_depth);
        out_lines.push(format!("{indent}{formatted_content}"));
        prev_blank = false;
    }

    while out_lines.last().is_some_and(String::is_empty) {
        out_lines.pop();
    }

    let mut result = out_lines.join("\n");
    if !result.is_empty() {
        result.push('\n');
    }
    Ok(result)
}

// Keep each string on one logical line so even its original line endings survive.
fn logical_lines(source: &str) -> impl Iterator<Item = &str> {
    let mut strings = syntax_spans(source)
        .into_iter()
        .filter(|span| span.kind == SyntaxKind::String)
        .peekable();
    let mut start = 0;
    source
        .match_indices(['\r', '\n'])
        .chain(std::iter::once((source.len(), "")))
        .filter_map(move |(end, _)| {
            while strings.next_if(|s| s.range.end <= end).is_some() {}
            if end < start || strings.peek().is_some_and(|s| s.range.contains(&end)) {
                return None;
            }
            let line = &source[start..end];
            start = end
                + if source[end..].starts_with("\r\n") {
                    2
                } else {
                    1
                };
            Some(line)
        })
}

fn scan_block_comment_only(line: &str) -> bool {
    let bytes = line.as_bytes();
    let mut i = 0;
    while i + 1 < bytes.len() {
        if bytes[i] == b'*' && bytes[i + 1] == b'/' {
            return false;
        }
        i += 1;
    }
    true
}

fn count_leading_closers(line: &str) -> usize {
    let mut count = 0;
    for ch in line.chars() {
        match ch {
            '}' | ']' | ')' => count += 1,
            ' ' | '\t' => {}
            _ => break,
        }
    }
    count
}

fn normalize_line_spacing(line: &str, in_block_comment: &mut bool, depth: &mut usize) -> String {
    let chars: Vec<char> = line.chars().collect();
    let mut out = String::with_capacity(line.len());
    let mut i = 0;
    let mut in_string = false;
    let mut escaped = false;
    let mut pending_space = false;

    while i < chars.len() {
        let ch = chars[i];
        if *in_block_comment {
            out.push(ch);
            if ch == '*' && chars.get(i + 1) == Some(&'/') {
                out.push('/');
                *in_block_comment = false;
                i += 2;
                continue;
            }
            i += 1;
            continue;
        }
        if in_string {
            out.push(ch);
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == '"' {
                in_string = false;
            }
            i += 1;
            continue;
        }
        if ch == '/' && chars.get(i + 1) == Some(&'/') {
            if !out.is_empty() && !out.ends_with(' ') {
                out.push(' ');
            }
            let comment: String = chars[i..].iter().collect();
            out.push_str(comment.trim_end_matches([' ', '\t']));
            break;
        }
        if ch == '/' && chars.get(i + 1) == Some(&'*') {
            if pending_space && !out.is_empty() && !out.ends_with(' ') {
                out.push(' ');
            }
            pending_space = false;
            out.push_str("/*");
            *in_block_comment = true;
            i += 2;
            continue;
        }
        if ch == '"' {
            if pending_space && !out.is_empty() && !out.ends_with([' ', '(', '[', '{']) {
                out.push(' ');
            }
            pending_space = false;
            in_string = true;
            out.push('"');
            i += 1;
            continue;
        }
        if ch == ' ' || ch == '\t' {
            pending_space = !out.is_empty();
            i += 1;
            continue;
        }
        match ch {
            '{' | '[' | '(' => *depth += 1,
            '}' | ']' | ')' => *depth = depth.saturating_sub(1),
            _ => {}
        }
        if matches!(ch, ',' | ';') {
            out.push(ch);
            if let Some(&next) = chars.get(i + 1) {
                if !matches!(next, ' ' | '\t' | ')' | ']' | '}' | ';' | ',') {
                    pending_space = true;
                }
            }
            i += 1;
            continue;
        }
        if (ch == '{' && !out.is_empty() && !out.ends_with([' ', '#', '[', '(', '{']))
            || (pending_space && !out.is_empty() && !matches!(ch, ')' | ']' | '}'))
        {
            out.push(' ');
        }
        pending_space = false;
        out.push(ch);
        i += 1;
    }

    out.trim_end_matches([' ', '\t']).to_string()
}
