//! Source assistance shared by Studio and the language server.

mod graph;
pub use graph::{edit_graph_binding, passage_trial_source, source_graph, source_graph_dot};

use crate::interpreter::builtins::{function_help, search_functions, FunctionHelp};
use crate::lexer::{source_bindings, syntax_spans, SyntaxKind, TokenType};
use std::ops::Range;

struct Study {
    name: &'static str,
    function: &'static str,
    title: Option<&'static str>,
    source: &'static str,
}

impl Study {
    const fn builtin(name: &'static str, source: &'static str) -> Self {
        Self {
            name,
            function: name,
            title: None,
            source,
        }
    }
}

const STUDIES: &[Study] = &[
    Study::builtin("solve_grid", include_str!("../examples/quartet-revision.carmen")),
    Study {
        name: "solve_passage",
        function: "solve_passage",
        title: Some("Suspension Study"),
        source: include_str!("../examples/suspension-study.carmen"),
    },
    Study {
        name: "imitation",
        function: "solve_grid",
        title: Some("Imitation and Return"),
        source: include_str!("../examples/imitation-and-return.carmen"),
    },
    Study::builtin("harmonize", include_str!("../examples/harmony-study.carmen")),
    Study::builtin("counterpoint", include_str!("../examples/counterpoint-study.carmen")),
    Study::builtin("tune", "1/4 [c4, tune(c4, 50), d4, tune(e4, -50)] mp;\n"),
    Study::builtin("edo", "1/8 (for (step in range(0, 20)) { edo(c4, step, 19); }) mp;\n"),
    Study {
        name: "eighth-tones",
        function: "edo",
        title: Some("Between Semitones"),
        source: include_str!("../examples/eighth-tones.carmen"),
    },
    Study::builtin("scale_pitch", "let ratios = [0, ratio_cents(9, 8), ratio_cents(5, 4), ratio_cents(3, 2), ratio_cents(5, 3)];\n1/8 (for (degree in range(-2, 8)) { scale_pitch(c4, degree, ratios); }) mp;\n"),
    Study::builtin("voice_lead", include_str!("../examples/voicing-study.carmen")),
    Study::builtin("with_pitches", "let theme = 1/4 [c4, e4, ~, g4] mp;\nlet answer = theme |> with_pitches([d4, f4, ab4]);\n[theme, answer];\n"),
    Study::builtin("with_rhythm", "let theme = [1/4 c4, 1/4 d4, 1/4 g4, 1/4 e4];\nlet answer = theme |> with_rhythm([1/8, 3/8, 1/8, 3/8]);\n[theme, answer];\n"),
    Study::builtin("with_dynamics", "let theme = 1/4 [c4, e4, g4, c5] mp;\nlet answer = theme |> with_dynamics([\"p\", \"mp\", \"mf\", \"f\"]);\n[theme, answer];\n"),
    Study::builtin("with_articulations", "let theme = 1/4 [c4, e4, g4, c5] mp;\nlet answer = theme |> with_articulations([\"staccato\", [\"staccato\", \"accent\"], [], \"tenuto\"]);\n[theme, answer];\n"),
    Study::builtin("retrograde", "let theme = [1/8 c4, 3/8 e4, 1/4 ~, 1/4 gs4];\n[theme, theme |> retrograde()];\n"),
    Study {
        name: "recurrence",
        function: "sieve",
        title: Some("Recurrence Study"),
        source: include_str!("../examples/recurrence-study.carmen"),
    },
    Study {
        name: "texture-and-form",
        function: "hocket",
        title: Some("Texture and Form"),
        source: include_str!("../examples/texture-and-form.carmen"),
    },
    Study {
        name: "phrases-and-cadences",
        function: "cadence_candidates",
        title: Some("Phrases and Cadences"),
        source: include_str!("../examples/phrases-and-cadences.carmen"),
    },
    Study {
        name: "overlapping-lines",
        function: "orchestrate_layers",
        title: Some("Overlapping Lines"),
        source: include_str!("../examples/overlapping-lines.carmen"),
    },
];

pub fn function_study(name: &str) -> Option<&'static str> {
    STUDIES
        .iter()
        .find(|study| study.name == name)
        .map(|study| study.source)
}

/// The executable examples and their built-in documentation for editor clients.
pub fn function_studies_json() -> String {
    serde_json::Value::Array(STUDIES.iter().map(|study| {
        let help = function_help(study.function).expect("studies refer to registered built-ins");
        serde_json::json!({"name":study.name, "title":study.title, "signature":help.signature(), "summary":help.summary, "source":study.source})
    }).collect()).to_string()
}

/// Append a scratch expression without editing the project or changing its include root.
pub fn experiment_source(project: &str, expression: &str) -> crate::errors::Result<String> {
    use crate::errors::{AddSpan, ErrorSource, Position, Span};

    let tokens = crate::tokenize(expression)?;
    let last = tokens
        .iter()
        .rev()
        .find(|token| !matches!(token.token_type, TokenType::Eof | TokenType::Comment(_)));
    let Some(last) = last else {
        return Err(
            ErrorSource::Argument("Enter a Carmen expression to try".into())
                .with_span(Span::single(Position::start())),
        );
    };
    if matches!(last.token_type, TokenType::Semicolon) {
        return Ok(format!("{project}\n{expression}\n"));
    }
    let end = expression
        .char_indices()
        .nth(last.span.end.offset)
        .map_or(expression.len(), |(start, _)| start);
    Ok(format!(
        "{project}\n{};{}\n",
        &expression[..end],
        &expression[end..]
    ))
}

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
