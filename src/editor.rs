//! Source assistance shared by Studio and the language server.

mod format;
mod graph;
mod ide;
mod studio;
pub use format::format_source;
pub(crate) use graph::entry_statements;
pub use graph::{edit_graph_binding, passage_trial_source, source_graph, source_graph_dot};
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use ide::{parser_offset, signature_help_in_project, span_byte_range, visit_references};
pub use ide::{
    source_code_actions, source_code_actions_json, source_completions_detailed,
    source_completions_detailed_json, source_definition, source_definition_json,
    source_inlay_hints, source_inlay_hints_json, source_inlay_hints_json_cancellable,
    source_signature_help, source_signature_help_json, CodeAction, CompletionItem,
    DefinitionTarget, DetailedCompletions, InlayHint, SignatureHelp,
};
#[cfg(not(target_arch = "wasm32"))]
pub use studio::export_dawproject_json;
pub use studio::{
    evaluate_plot_json, evaluate_plot_json_cancellable, export_midi_mpe_json, format_source_json,
    nudge_source_pitch_json, pitch_class_details_json, value_plot_json,
};

use crate::interpreter::builtins::{
    function_categories, function_help, search_functions, FunctionHelp,
};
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
    Study::builtin("solve_grid", include_str!("../tests/fixtures/workspace/quartet-revision.carmen")),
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
    Study::builtin("harmonize", include_str!("../tests/fixtures/workspace/harmony-study.carmen")),
    Study::builtin("counterpoint", include_str!("../tests/fixtures/workspace/counterpoint-study.carmen")),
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
        source: include_str!("../tests/fixtures/workspace/recurrence-study.carmen"),
    },
    Study {
        name: "texture-and-form",
        function: "hocket",
        title: Some("Texture and Form"),
        source: include_str!("../tests/fixtures/workspace/texture-and-form.carmen"),
    },
    Study {
        name: "phrases-and-cadences",
        function: "cadence_candidates",
        title: Some("Phrases and Cadences"),
        source: include_str!("../tests/fixtures/workspace/phrases-and-cadences.carmen"),
    },
    Study {
        name: "overlapping-lines",
        function: "orchestrate_layers",
        title: Some("Overlapping Lines"),
        source: include_str!("../tests/fixtures/workspace/overlapping-lines.carmen"),
    },
    Study::builtin("tonality_map", "let theme = 1/8 [c4, cs4, eb4, g4, a4, b4];\n[theme, tonality_map(theme, scale(d4, \"dorian\"))];\n"),
    Study::builtin("harmonic_path", "let motif = 1/8 [c4, d4, e4, g4];\nharmonic_path(motif, [chord(c4, \"major\"), chord(a3, \"min7\"), chord(f3, \"maj7\"), chord(g3, \"dom7\")]);\n"),
    Study::builtin("counterpoint_species", "let cantus = 1/1 [c4, d4, f4, e4, d4, c4];\n[counterpoint_species(cantus, 2, g4, g5, above=true, scale_name=\"major\"), cantus];\n"),
    Study::builtin("markov_generate", "let seed_melody = [c4, d4, e4, g4, e4, d4, c4, e4, g4, a4, g4];\nlet notes = markov_generate(seed_melody, 12, seed=7, order=1);\n1/8 notes mp;\n"),
    Study::builtin("cellular_automaton", "let grid = cellular_automaton(30, [0, 0, 0, 1, 0, 0, 0], 4);\nlet pal = scale(c4, \"pentatonic_major\");\nflatten(map(grid, fn(row) => map(row, fn(cell) => if (cell == 1) { 1/16 e4; } else { 1/16 ~; })));\n"),
    Study::builtin("vector_to_pitch", "let contour = gen_sine(16, 2, 0, 1);\nlet pitches = vector_to_pitch(contour, c4, e5, scale(c4, \"lydian\"));\nlet dyn_curve = vector_to_dynamic(contour, \"p\", \"f\");\nmake_phrase(repeat(1/16, 16), pitches, dyn_curve);\n"),
    Study::builtin("make_phrase", "make_phrase([1/8, 1/8, 1/4, 1/8, 3/8], [c4, e4, g4, b4, c5], [\"p\", \"mp\", \"mf\", \"f\", \"mf\"], [\"staccato\", [], \"tenuto\", \"accent\", []]);\n"),
    Study::builtin("forte_name", "let label = forte_name({c4, e4, fs4, b4});\nwith_text(1/4 [c4, e4, fs4, b4] mf, label);\n"),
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
        serde_json::json!({"name":study.name, "title":study.title, "signature":help.signature(), "summary":help.summary, "category":help.category, "example":help.example, "source":study.source})
    }).collect()).to_string()
}

/// Complete categorized catalog of built-in functions and examples for editor clients.
pub fn function_catalog_json() -> String {
    let functions: Vec<_> = search_functions("")
        .into_iter()
        .map(|help| {
            let study = STUDIES
                .iter()
                .find(|entry| entry.function == help.name)
                .map(|entry| entry.source);
            serde_json::json!({
                "name": help.name,
                "parameters": help.parameters,
                "signature": help.signature(),
                "summary": help.summary,
                "category": help.category,
                "example": help.example,
                "study": study,
            })
        })
        .collect();
    serde_json::json!({
        "categories": function_categories(),
        "functions": functions,
    })
    .to_string()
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
