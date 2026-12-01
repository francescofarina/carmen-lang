use super::{Lexer, TokenType};
use std::ops::Range;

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
