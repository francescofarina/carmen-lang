//! Comment-preserving source formatter for Carmen files.

use crate::errors::Result;

/// Format valid Carmen source code while preserving comments, strings, and line groupings.
pub fn format_source(source: &str) -> Result<String> {
    crate::editor::entry_statements(source)?;
    let normalized = source.replace("\r\n", "\n").replace('\r', "\n");
    let raw_lines: Vec<&str> = normalized.split('\n').collect();

    let mut out_lines: Vec<String> = Vec::with_capacity(raw_lines.len());
    let mut stack: Vec<char> = Vec::new();
    let mut in_block_comment = false;
    let mut prev_blank = true; // trims leading blank lines

    for raw in raw_lines {
        let trimmed_end = raw.trim_end_matches([' ', '\t']);
        if in_block_comment {
            let trimmed_start = trimmed_end.trim_start_matches([' ', '\t']);
            if trimmed_start.is_empty() {
                if !prev_blank {
                    out_lines.push(String::new());
                    prev_blank = true;
                }
            } else {
                let indent = "    ".repeat(stack.len());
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
        let indent_depth = stack.len().saturating_sub(leading_closers);
        let formatted_content = normalize_line_spacing(content, &mut in_block_comment);
        update_delimiter_stack(content, &mut stack, &mut false);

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

fn update_delimiter_stack(line: &str, stack: &mut Vec<char>, started_in_block: &mut bool) {
    let chars: Vec<char> = line.chars().collect();
    let mut i = 0;
    let mut in_string = false;
    let mut escaped = false;
    let mut in_block = *started_in_block;

    while i < chars.len() {
        let ch = chars[i];
        if in_block {
            if ch == '*' && chars.get(i + 1) == Some(&'/') {
                in_block = false;
                i += 2;
                continue;
            }
            i += 1;
            continue;
        }
        if in_string {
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
            break;
        }
        if ch == '/' && chars.get(i + 1) == Some(&'*') {
            in_block = true;
            i += 2;
            continue;
        }
        match ch {
            '"' => in_string = true,
            '{' | '[' | '(' => stack.push(ch),
            '}' => {
                if let Some(pos) = stack.iter().rposition(|c| *c == '{') {
                    stack.drain(pos..);
                }
            }
            ']' => {
                if let Some(pos) = stack.iter().rposition(|c| *c == '[') {
                    stack.drain(pos..);
                }
            }
            ')' => {
                if let Some(pos) = stack.iter().rposition(|c| *c == '(') {
                    stack.drain(pos..);
                }
            }
            _ => {}
        }
        i += 1;
    }
    *started_in_block = in_block;
}

fn normalize_line_spacing(line: &str, in_block_comment: &mut bool) -> String {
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
