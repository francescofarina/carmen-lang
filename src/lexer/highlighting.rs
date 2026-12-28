use super::{Lexer, Token, TokenType};
use crate::errors::Span;
use std::ops::{Range, RangeInclusive};

/// Collect declared names from a draft without evaluating it. With a cursor,
/// also include declarations in the blocks enclosing that position.
pub fn source_bindings(source: &str, cursor: Option<usize>) -> Vec<String> {
    let cursor = cursor
        .and_then(|byte| source.get(..byte))
        .map(|prefix| prefix.chars().count());
    let tokens = draft_tokens(source);
    let mut visible: Vec<_> = bindings(&tokens)
        .into_iter()
        .filter(|binding| match cursor {
            Some(at) => binding.scope.contains(&at) || binding.span.end.offset == at,
            None => binding.global,
        })
        .map(|binding| binding.name.to_owned())
        .collect();
    visible.sort_unstable();
    visible.dedup();
    visible
}

struct Binding<'a> {
    name: &'a str,
    span: Span,
    scope: RangeInclusive<usize>,
    global: bool,
}

fn bindings(tokens: &[Token]) -> Vec<Binding<'_>> {
    let closing = closing_tokens(tokens);
    let start_at = |i: usize| tokens.get(i).map_or(usize::MAX, |t| t.span.start.offset);
    let mut blocks = Vec::new();
    let mut bindings = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        if blocks.last() == Some(&index) {
            blocks.pop();
        }
        let kind = &token.token_type;
        if *kind == TokenType::LeftBrace {
            blocks.push(closing[index]);
        }
        let declaration = matches!(kind, TokenType::Let | TokenType::Def)
            || matches!(kind, TokenType::Identifier(name) if name == "control");
        if declaration {
            if let Some(Token {
                token_type: TokenType::Identifier(name),
                span,
            }) = tokens.get(index + 1)
            {
                // Evaluate a let initializer in the previous scope, but allow recursive defs.
                let start = if *kind == TokenType::Let {
                    let end = expression_end(tokens, &closing, index + 2);
                    tokens.get(end).map_or(usize::MAX, |t| t.span.end.offset)
                } else {
                    span.end.offset
                };
                bindings.push(Binding {
                    name,
                    span: *span,
                    scope: start..=blocks.last().map_or(usize::MAX, |&i| start_at(i)),
                    global: blocks.is_empty(),
                });
            }
        }
        let header = match kind {
            TokenType::Def => index + 2,
            TokenType::Fn | TokenType::For => index + 1,
            _ => continue,
        };
        if !matches!(
            tokens.get(header).map(|token| &token.token_type),
            Some(TokenType::LeftParen)
        ) {
            continue;
        }
        let end = closing[header];
        if end == tokens.len() {
            continue;
        }
        let body_end = start_at(expression_end(tokens, &closing, end + 1));
        let mut parameters = &tokens[header + 1..end];
        if *kind == TokenType::For {
            if !matches!(
                parameters.get(1).map(|t| &t.token_type),
                Some(TokenType::In)
            ) {
                continue;
            }
            parameters = &parameters[..1];
        }
        for parameter in parameters {
            if let TokenType::Identifier(name) = &parameter.token_type {
                bindings.push(Binding {
                    name,
                    span: parameter.span,
                    scope: tokens[end].span.end.offset..=body_end,
                    global: false,
                });
            }
        }
    }
    bindings
}

/// Each occurrence and its lexical declaration, in source order. Unbound names
/// (including built-ins) stay separate from same-named local declarations.
pub(crate) fn identifier_bindings(source: &str, name: &str) -> Vec<(Span, Option<Span>)> {
    let tokens = draft_tokens(source);
    let mut declarations = bindings(&tokens)
        .into_iter()
        .filter(|b| b.name == name)
        .peekable();
    let mut active = Vec::new();
    let mut occurrences = Vec::new();
    for (i, token) in tokens.iter().enumerate() {
        if !matches!(&token.token_type, TokenType::Identifier(ident) if ident == name) {
            continue;
        }
        let span = token.span;
        while let Some(binding) = declarations.next_if(|b| b.span.start.offset <= span.start.offset)
        {
            active.push(binding);
        }
        while active
            .last()
            .is_some_and(|b| *b.scope.end() < span.start.offset)
        {
            active.pop();
        }
        let declaration = active
            .iter()
            .rev()
            .find(|b| b.span == span || b.scope.contains(&span.start.offset))
            .map(|b| b.span);
        // Metadata keys and named argument labels are not variable uses.
        if declaration != Some(span)
            && (i > 0 && tokens[i - 1].token_type == TokenType::At
                || matches!(
                    tokens.get(i + 1).map(|t| &t.token_type),
                    Some(TokenType::Assign)
                ))
        {
            continue;
        }
        occurrences.push((span, declaration));
    }
    // Keep part-name navigation as a fallback; a real variable always takes precedence.
    if occurrences.iter().any(|(_, binding)| binding.is_none()) {
        if let Some(pair) = tokens.windows(2).find(|pair| {
            pair[0].token_type == TokenType::Part
                && matches!(&pair[1].token_type, TokenType::String(label) if label == name)
        }) {
            let part = pair[1].span;
            for (_, binding) in &mut occurrences {
                binding.get_or_insert(part);
            }
            let at = occurrences.partition_point(|(span, _)| span.start.offset < part.start.offset);
            occurrences.insert(at, (part, Some(part)));
        }
    }
    occurrences
}

pub(crate) fn draft_tokens(source: &str) -> Vec<Token> {
    let mut lexer = Lexer::new(source);
    let mut tokens = Vec::new();
    while !lexer.is_at_end() {
        lexer.skip_whitespace();
        if lexer.is_at_end() {
            break;
        }
        if let Ok(token) = lexer.next_token() {
            if !matches!(token.token_type, TokenType::Comment(_)) {
                tokens.push(token);
            }
        }
    }
    tokens
}

fn closing_tokens(tokens: &[Token]) -> Vec<usize> {
    use TokenType::*;
    let mut closing = vec![tokens.len(); tokens.len()];
    let mut open = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let expected = match token.token_type {
            LeftParen => RightParen,
            LeftBrace => RightBrace,
            LeftBracket => RightBracket,
            _ => {
                if open
                    .last()
                    .is_some_and(|(_, kind)| *kind == token.token_type)
                {
                    let (start, _) = open.pop().unwrap();
                    closing[start] = index;
                }
                continue;
            }
        };
        open.push((index, expected));
    }
    closing
}

fn expression_end(tokens: &[Token], closing: &[usize], mut index: usize) -> usize {
    use TokenType::*;
    if matches!(
        tokens.get(index).map(|token| &token.token_type),
        Some(LeftBrace)
    ) {
        return closing[index];
    }
    // shortcut: recover an unbraced draft until its enclosing separator, use an error-recovering parser when richer scope information is needed.
    let mut branches = 0;
    while let Some(token) = tokens.get(index) {
        match token.token_type {
            Comma | Semicolon | RightParen | RightBrace | RightBracket => break,
            Else if branches == 0 => break,
            If | Else => {
                if token.token_type == If {
                    branches += 1;
                } else {
                    branches -= 1;
                }
                index += 1;
            }
            LeftParen | LeftBrace | LeftBracket => index = closing[index].saturating_add(1),
            _ => index += 1,
        }
    }
    index.min(tokens.len())
}

/// Return the replacement range, text and caret offset for an indented editor keystroke.
/// All positions count UTF-8 bytes. Returning None leaves the keystroke to the editor.
pub fn source_indentation(
    source: &str,
    selection: Range<usize>,
    typed: char,
) -> Option<(Range<usize>, String, usize)> {
    fn leading_space(line: &str) -> &str {
        &line[..line.len() - line.trim_start_matches([' ', '\t']).len()]
    }

    let prefix = source.get(..selection.start)?;
    let suffix = source.get(selection.end..)?;
    source.get(selection.clone())?;
    let line = prefix.rsplit('\n').next()?;
    let indent = leading_space(line);
    if typed != '\n' && (!matches!(typed, '}' | ']' | ')') || line != indent) {
        return None;
    }

    let mut lexer = Lexer::new(prefix);
    let mut openers = Vec::new();
    let mut comment = false;
    while !lexer.is_at_end() {
        lexer.skip_whitespace();
        if lexer.is_at_end() {
            break;
        }
        let first = lexer.peek();
        let Ok(token) = lexer.next_token() else {
            if first == '"' && lexer.is_at_end() {
                return None;
            }
            continue;
        };
        let line_number = token.span.start.line;
        let close = match token.token_type {
            TokenType::LeftBrace => '}',
            TokenType::LeftBracket => ']',
            TokenType::LeftParen => ')',
            TokenType::RightBrace | TokenType::RightBracket | TokenType::RightParen => {
                if openers.last().is_some_and(|&(close, _)| close == first) {
                    openers.pop();
                }
                continue;
            }
            TokenType::Comment(_) => {
                comment = lexer.is_at_end();
                continue;
            }
            _ => continue,
        };
        openers.push((close, line_number));
    }

    if typed != '\n' {
        let (close, line_number) = openers.pop()?;
        let aligned = leading_space(prefix.split('\n').nth(line_number - 1)?);
        if close != typed || aligned == indent {
            return None;
        }
        let replacement = format!("{aligned}{typed}");
        let caret = replacement.len();
        return Some((
            selection.start - indent.len()..selection.end,
            replacement,
            caret,
        ));
    }

    let newline = if prefix.contains("\r\n")
        || suffix
            .split_once('\n')
            .is_some_and(|(line, _)| line.ends_with('\r'))
    {
        "\r\n"
    } else {
        "\n"
    };
    let mut replacement = format!("{newline}{indent}");
    let mut range = selection;
    if let Some(&(close, _)) = openers
        .last()
        .filter(|&&(_, line)| line == lexer.current_position.line)
    {
        replacement.push_str(if indent.ends_with('\t') { "\t" } else { "    " });
        let caret = replacement.len();
        let after_space = suffix.trim_start_matches([' ', '\t']);
        if !comment && after_space.starts_with(close) {
            range.end += suffix.len() - after_space.len();
            replacement.push_str(newline);
            replacement.push_str(indent);
        }
        return Some((range, replacement, caret));
    }
    let caret = replacement.len();
    Some((range, replacement, caret))
}

/// A category used to color Carmen source text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SyntaxKind {
    Keyword,
    Number,
    Pitch,
    Marking,
    String,
    Comment,
    Metadata,
    Operator,
    Function,
}

/// A styled range of UTF-8 bytes in the original source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SyntaxSpan {
    pub range: Range<usize>,
    pub kind: SyntaxKind,
}

/// Returns styled byte ranges in source order, including while edits are incomplete.
/// Lexical errors leave unrelated tokens available for highlighting.
pub fn syntax_spans(source: &str) -> Vec<SyntaxSpan> {
    let mut lexer = Lexer::new(source);
    let offsets: Vec<_> = source
        .char_indices()
        .map(|(offset, _)| offset)
        .chain(std::iter::once(source.len()))
        .collect();
    let mut spans = Vec::new();

    while !lexer.is_at_end() {
        lexer.skip_whitespace();
        if lexer.is_at_end() {
            break;
        }
        let start = lexer.position;
        let first = lexer.peek();
        let kind = match lexer.next_token().map(|token| token.token_type) {
            Ok(token) => match token {
                TokenType::Let
                | TokenType::Def
                | TokenType::Fn
                | TokenType::If
                | TokenType::Else
                | TokenType::For
                | TokenType::While
                | TokenType::In
                | TokenType::Return
                | TokenType::Part
                | TokenType::Staff
                | TokenType::Timeline
                | TokenType::Movement
                | TokenType::Score
                | TokenType::And
                | TokenType::Or
                | TokenType::Not
                | TokenType::True
                | TokenType::False => SyntaxKind::Keyword,
                TokenType::Number(_) | TokenType::Duration(_) => SyntaxKind::Number,
                TokenType::Pitch(_) | TokenType::Tilde => SyntaxKind::Pitch,
                TokenType::Dynamic(_) | TokenType::Attribute(_) => SyntaxKind::Marking,
                TokenType::String(_) => SyntaxKind::String,
                TokenType::Comment(_) => SyntaxKind::Comment,
                TokenType::At => {
                    if lexer.peek().is_ascii_alphabetic() || lexer.peek() == '_' {
                        let _ = lexer.next_token();
                    }
                    SyntaxKind::Metadata
                }
                TokenType::Plus
                | TokenType::Minus
                | TokenType::Multiply
                | TokenType::Divide
                | TokenType::Modulo
                | TokenType::Assign
                | TokenType::Equal
                | TokenType::NotEqual
                | TokenType::Less
                | TokenType::Greater
                | TokenType::LessEqual
                | TokenType::GreaterEqual
                | TokenType::FatArrow
                | TokenType::Ampersand
                | TokenType::Pipe => SyntaxKind::Operator,
                TokenType::Identifier(ref name)
                    if name == "control"
                        && lexer.input[lexer.position..]
                            .iter()
                            .find(|c| !c.is_whitespace())
                            .is_some_and(|c| c.is_ascii_alphabetic() || *c == '_') =>
                {
                    SyntaxKind::Keyword
                }
                TokenType::Identifier(_)
                    if lexer.input[lexer.position..]
                        .iter()
                        .find(|c| !c.is_whitespace())
                        == Some(&'(') =>
                {
                    SyntaxKind::Function
                }
                _ => continue,
            },
            Err(_) if first == '"' => SyntaxKind::String,
            Err(_) => continue,
        };
        spans.push(SyntaxSpan {
            range: offsets[start]..offsets[lexer.position],
            kind,
        });
    }
    spans
}

#[cfg(test)]
mod tests {
    use super::source_indentation;

    #[test]
    fn indents_drafts_without_treating_strings_or_comments_as_code() {
        fn edit(marked: &str, key: char) -> Option<(String, usize)> {
            let (before, after) = marked.split_once('§').unwrap();
            let mut source = format!("{before}{after}");
            let cursor = before.len();
            let (range, replacement, caret) = source_indentation(&source, cursor..cursor, key)?;
            let cursor = range.start + caret;
            source.replace_range(range, &replacement);
            Some((source, cursor))
        }

        assert_eq!(
            edit("    part \"Écho\" {§  };", '\n'),
            Some((
                "    part \"Écho\" {\n        \n    };".into(),
                "    part \"Écho\" {\n        ".len()
            ))
        );
        assert_eq!(edit("\t[§", '\n'), Some(("\t[\n\t\t".into(), 5)));
        assert_eq!(edit("[c4,§", '\n'), Some(("[c4,\n    ".into(), 9)));
        assert_eq!(edit("  // {§", '\n'), Some(("  // {\n  ".into(), 9)));
        assert_eq!(
            edit("  let text = \"{\";§", '\n'),
            Some(("  let text = \"{\";\n  ".into(), 20))
        );
        assert_eq!(edit("  let text = \"{§", '\n'), None);
        assert_eq!(edit("{ // §}", '\n'), Some(("{ // \n    }".into(), 10)));
        assert_eq!(edit("  [\n      §", ']'), Some(("  [\n  ]".into(), 7)));
        assert_eq!(edit("  [\n      §", '}'), None);
    }
}
