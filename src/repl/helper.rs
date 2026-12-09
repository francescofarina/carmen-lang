use std::borrow::Cow::{self, Borrowed, Owned};
use std::cell::RefCell;
use std::rc::Rc;

use rustyline::completion::{Completer, Pair};
use rustyline::error::ReadlineError;
use rustyline::highlight::{CmdKind, Highlighter};
use rustyline::hint::{Hinter, HistoryHinter};
use rustyline::validate::{ValidationContext, ValidationResult, Validator};
use rustyline::{Context, Helper};

use crate::interpreter::Interpreter;
use crate::lexer::{syntax_spans, SyntaxKind};

/// Helper struct that provides completion, highlighting, hinting, and validation
/// for the Carmen REPL using the rustyline library.
///
/// This integrates with rustyline to provide an enhanced interactive experience:
/// - Auto-completion for REPL commands and variable names
/// - Carmen syntax highlighting
/// - Command history hints
/// - Input validation
pub struct ReplHelper {
    /// Shared interpreter instance used to get available variables for completion
    pub interpreter: Rc<RefCell<Interpreter>>,
    /// Provides hints based on command history
    hinter: HistoryHinter,
}

impl ReplHelper {
    /// Creates a new REPL helper with the given interpreter reference.
    ///
    /// # Arguments
    /// * `interpreter` - Shared reference to the interpreter for variable completion
    pub fn new(interpreter: Rc<RefCell<Interpreter>>) -> Self {
        Self {
            interpreter,
            hinter: HistoryHinter {},
        }
    }

    /// Finds the word boundary for completion at the cursor position.
    ///
    /// This identifies the start of the current word being typed, considering
    /// alphanumeric characters, underscores, and backslashes (for REPL commands)
    /// as valid word characters.
    ///
    /// # Arguments
    /// * `line` - The complete input line
    /// * `pos` - The cursor position within the line
    ///
    /// # Returns
    /// A tuple of (word_start_position, word_text)
    fn find_word_to_complete<'a>(&self, line: &'a str, pos: usize) -> (usize, &'a str) {
        let line_before_cursor = &line[..pos];
        let mut word_start = 0;
        // Scan backwards to find the start of the current word
        for (i, c) in line_before_cursor.char_indices().rev() {
            if !(c.is_alphanumeric() || c == '_' || c == '\\') {
                word_start = i + c.len_utf8();
                break;
            }
        }
        (word_start, &line[word_start..pos])
    }

    /// Generates completion suggestions for the given word prefix.
    ///
    /// This provides completion for:
    /// - REPL commands (\\help, \\clear, \\quit, \\view, \\inspect)
    /// - Variable names from the current interpreter scope
    ///
    /// # Arguments
    /// * `word` - The partial word to complete
    ///
    /// # Returns
    /// Vector of completion pairs (display text and replacement text)
    fn get_completions(&self, word: &str) -> Vec<Pair> {
        let mut completions = Vec::new();
        if word.is_empty() {
            return completions;
        }

        // Available REPL commands
        let commands = [
            "\\help",
            "\\functions",
            "\\clear",
            "\\quit",
            "\\view",
            "\\inspect",
        ];

        // Get all variable names from the interpreter
        let interpreter = self.interpreter.borrow();

        // Add matching REPL commands
        for cmd in commands.iter() {
            if cmd.starts_with(word) {
                completions.push(Pair {
                    display: (*cmd).to_string(),
                    replacement: (*cmd).to_string(),
                });
            }
        }

        // Add matching variable names
        for symbol in interpreter.get_all_symbols() {
            if symbol.starts_with(word) {
                completions.push(Pair {
                    display: interpreter.completion_label(&symbol),
                    replacement: symbol,
                });
            }
        }

        completions
    }
}

impl Helper for ReplHelper {}

impl Completer for ReplHelper {
    type Candidate = Pair;

    fn complete(
        &self,
        line: &str,
        pos: usize,
        _ctx: &Context<'_>,
    ) -> Result<(usize, Vec<Self::Candidate>), ReadlineError> {
        let (start, word) = self.find_word_to_complete(line, pos);
        let completions = self.get_completions(word);
        Ok((start, completions))
    }
}

impl Hinter for ReplHelper {
    type Hint = String;

    /// Provides hints based on command history.
    ///
    /// This delegates to the built-in history hinter to show potential
    /// completions based on previously entered commands.
    fn hint(&self, line: &str, pos: usize, ctx: &Context<'_>) -> Option<String> {
        self.hinter.hint(line, pos, ctx)
    }
}

impl Highlighter for ReplHelper {
    fn highlight<'l>(&self, line: &'l str, _pos: usize) -> Cow<'l, str> {
        if line.starts_with('\\') {
            return Borrowed(line);
        }
        let spans = syntax_spans(line);
        if spans.is_empty() {
            return Borrowed(line);
        }
        let mut styled = String::with_capacity(line.len());
        let mut end = 0;
        for span in spans {
            let color = match span.kind {
                SyntaxKind::Keyword => "\x1b[35m",
                SyntaxKind::Number => "\x1b[36m",
                SyntaxKind::Pitch => "\x1b[33m",
                SyntaxKind::Marking | SyntaxKind::Metadata => "\x1b[94m",
                SyntaxKind::String => "\x1b[32m",
                SyntaxKind::Comment => "\x1b[90m",
                SyntaxKind::Operator => "\x1b[96m",
                SyntaxKind::Function => "\x1b[34m",
            };
            styled.push_str(&line[end..span.range.start]);
            end = span.range.end;
            styled.push_str(color);
            styled.push_str(&line[span.range]);
            styled.push_str("\x1b[0m");
        }
        styled.push_str(&line[end..]);
        Owned(styled)
    }

    fn highlight_char(&self, line: &str, _pos: usize, kind: CmdKind) -> bool {
        !line.is_empty() && kind != CmdKind::MoveCursor
    }

    /// Highlights the prompt (currently no special highlighting).
    fn highlight_prompt<'b, 's: 'b, 'p: 'b>(
        &'s self,
        prompt: &'p str,
        _default: bool,
    ) -> Cow<'b, str> {
        Borrowed(prompt)
    }

    /// Highlights hints with bold formatting.
    fn highlight_hint<'h>(&self, hint: &'h str) -> Cow<'h, str> {
        Owned("\x1b[1m".to_owned() + hint + "\x1b[m")
    }

    /// Highlights completion candidates (currently no special highlighting).
    fn highlight_candidate<'c>(
        &self,
        candidate: &'c str,
        _completion: rustyline::CompletionType,
    ) -> Cow<'c, str> {
        Borrowed(candidate)
    }
}

fn delimiters_balanced(input: &str) -> bool {
    let mut stack = Vec::new();
    let mut chars = input.chars().peekable();
    let mut in_string = false;
    let mut escaped = false;
    let mut in_comment = false;

    while let Some(ch) = chars.next() {
        if in_comment {
            if ch == '\n' {
                in_comment = false;
            }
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
            continue;
        }
        match ch {
            '"' => in_string = true,
            '/' if chars.peek() == Some(&'/') => {
                chars.next();
                in_comment = true;
            }
            '{' | '[' | '(' => stack.push(ch),
            '}' | ']' | ')' => {
                let expected = match ch {
                    '}' => '{',
                    ']' => '[',
                    ')' => '(',
                    _ => unreachable!(),
                };
                if stack.pop() != Some(expected) {
                    return true;
                }
            }
            _ => {}
        }
    }
    stack.is_empty()
}

impl Validator for ReplHelper {
    /// Checks delimiter balance so multi-line blocks continue onto the next line.
    fn validate(&self, ctx: &mut ValidationContext) -> rustyline::Result<ValidationResult> {
        if delimiters_balanced(ctx.input()) {
            Ok(ValidationResult::Valid(None))
        } else {
            Ok(ValidationResult::Incomplete)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn completions_display_signatures_and_insert_only_the_name() {
        let interpreter = Rc::new(RefCell::new(Interpreter::new()));
        crate::run_with_interpreter(
            &mut interpreter.borrow_mut(),
            "def my_phrase(root) { root; };",
        )
        .unwrap();
        let helper = ReplHelper::new(interpreter);
        let line = "theme |> with_pi";
        let (start, prefix) = helper.find_word_to_complete(line, line.len());
        assert_eq!(&line[start..], "with_pi");
        let matches = helper.get_completions(prefix);
        assert_eq!(matches.len(), 1);
        assert_eq!(matches[0].display, "with_pitches(phrase, pitches)");
        assert_eq!(matches[0].replacement, "with_pitches");
        assert_eq!(
            helper.get_completions("my_ph")[0].display,
            "my_phrase(root)"
        );
        assert_eq!(
            helper.get_completions("\\fun")[0].replacement,
            "\\functions"
        );
    }

    #[test]
    fn delimiter_balance_ignores_strings_and_comments() {
        assert!(delimiters_balanced("let x = 1;"));
        assert!(!delimiters_balanced("score {"));
        assert!(!delimiters_balanced("let x = [1, 2"));
        assert!(delimiters_balanced("let s = \"{\";"));
        assert!(delimiters_balanced("let x = 1; // { unclosed"));
        assert!(delimiters_balanced(
            "score {\n  timeline { part \"A\" { 1/4 c4; }; };\n};"
        ));
    }
}
