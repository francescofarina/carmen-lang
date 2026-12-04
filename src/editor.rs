//! Source assistance shared by Studio and the language server.

use crate::interpreter::builtins::{function_help, search_functions, FunctionHelp};
use crate::lexer::{source_bindings, syntax_spans, SyntaxKind};
use std::ops::Range;

/// Find visible names and the UTF-8 byte range to replace, even in an incomplete draft.
pub fn source_completions(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<(Range<usize>, Vec<String>)> {
    let range = identifier_range(source, cursor)?;
    let prefix = &source[range.start..cursor];
    let mut names: Vec<_> = search_functions("")
        .into_iter()
        .map(|help| help.name.to_owned())
        .chain(source_bindings(source, Some(cursor)))
        .chain(project_names)
        .filter(|name| name.starts_with(prefix) && name != &source[range.clone()])
        .collect();
    names.sort_unstable();
    names.dedup();
    Some((range, names))
}

/// Look up documentation for a built-in or alias at the supplied UTF-8 byte offset.
pub fn source_hover(
    source: &str,
    cursor: usize,
    project_names: impl IntoIterator<Item = String>,
) -> Option<(Range<usize>, FunctionHelp)> {
    let range = identifier_range(source, cursor)?;
    let name = &source[range.clone()];
    let help = function_help(name)?;
    if source_bindings(source, Some(range.end))
        .into_iter()
        .chain(project_names)
        .any(|binding| binding == name)
    {
        return None;
    }
    Some((range, help))
}

fn identifier_range(source: &str, cursor: usize) -> Option<Range<usize>> {
    let before = source.get(..cursor)?;
    let word = |ch: char| ch.is_ascii_alphanumeric() || ch == '_';
    let start = before.trim_end_matches(word).len();
    let end = source.len() - source[cursor..].trim_start_matches(word).len();
    if source[..start].ends_with(['@', '#'])
        || source[start..end].starts_with(|ch: char| ch.is_ascii_digit())
        || syntax_spans(source).iter().any(|span| {
            matches!(span.kind, SyntaxKind::Comment | SyntaxKind::String)
                && span.range.start <= cursor
                && cursor <= span.range.end
        })
    {
        return None;
    }
    Some(start..end)
}
