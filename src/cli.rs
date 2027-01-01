//! Command-line interface.
//!
//! This module provides the main CLI entry point and command handlers for:
//! - Running Carmen scripts
//! - Interactive REPL mode
//! - Parsing and tokenizing files
//! - AST inspection
//! - Exporting scores to various formats (text, LilyPond)

mod wav;

use crate::analysis::{
    changed_bars_csv, compare_movement_bars, RhythmScope, ScoreAnalysis, ScoreChanges,
};
use crate::common::fraction::Fraction;
use crate::core::Score;
use crate::cue_sheet::{compare_cue_timing, cue_points, cue_sheet_csv, cue_timing_csv};
use crate::exporter::{midi::MidiExporter, write_export_file, DeliveryReport};
use crate::performance::Performance;
use crate::project::ProjectSource;
use crate::spectra::notation::Mode as TimbreMode;
use crate::spectrum::PitchGrid;
use crate::{
    errors::{reporter, AddSpan, CarmenError, ErrorSource, Position, Span},
    parse, run, run_with_controls, tokenize, ExportConfig, ExportFormat, ExportManager,
    ExportOutput, Value,
};
use std::collections::BTreeMap;
use std::io::{self, IsTerminal, Write};
use std::path::Path;

/// Main CLI entry point that handles all command-line operations.
///
/// This function parses command-line arguments and delegates to appropriate handlers.
/// If any operation fails, it prints an error message and exits with code 1.
pub fn run_cli() {
    if let Err(e) = run_cli_app() {
        let message = e.to_string();
        if !message.is_empty() {
            eprintln!("Error: {message}");
        }
        std::process::exit(1);
    }
}

/// Parses command-line arguments and routes to appropriate functionality.
///
/// Supported modes:
/// - No args: Start REPL
/// - 1 arg: Run Carmen file
/// - 2 args: Parse, tokenize, or inspect operations
/// - 3+ args: Inspect with output file or export operations
fn run_cli_app() -> Result<(), ErrorSource> {
    let mut args: Vec<String> = std::env::args().collect();
    let mut controls = BTreeMap::new();
    let mut first = 1;
    while args.get(first).is_some_and(|arg| arg == "--set") {
        let (name, value) = args
            .get(first + 1)
            .and_then(|arg| arg.split_once('='))
            .filter(|(name, _)| !name.is_empty())
            .ok_or_else(|| ErrorSource::Cli("Use --set <control>=<integer>".into()))?;
        let value: i32 = value.parse().map_err(|_| {
            ErrorSource::Cli(format!("Control '{name}' needs a signed 32-bit integer"))
        })?;
        if controls.insert(name.to_owned(), value).is_some() {
            return Err(ErrorSource::Cli(format!(
                "Control '{name}' was set more than once"
            )));
        }
        first += 2;
    }
    args.drain(1..first);
    let supports_controls = match args.get(1).map(String::as_str) {
        Some("--export" | "--midi-clip") => true,
        Some("-h" | "-V") => false,
        Some(file) => args.len() == 2 && !file.starts_with("--"),
        None => false,
    };
    if !controls.is_empty() && !supports_controls {
        return Err(ErrorSource::Cli(
            "Use --set before a score file or an export command".into(),
        ));
    }

    if let [_, flag, rest @ ..] = args.as_slice() {
        if flag == "--osc" {
            let (target, prefix, file) = match rest {
                [target, file] => (target.as_str(), "/carmen", file.as_str()),
                [target, opt, prefix, file] if opt == "--osc-prefix" => {
                    (target.as_str(), prefix.as_str(), file.as_str())
                }
                _ => {
                    return Err(ErrorSource::Cli(
                        "Usage: --osc <host:port> [--osc-prefix </prefix>] <file.carmen>".into(),
                    ))
                }
            };
            let score = read_score(file, &controls, None)?;
            let performance = crate::performance::Performance::from_score(&score)
                .map_err(|error| error.source)?;
            let sender = crate::osc::OscSender::new(target, prefix)
                .map_err(|e| ErrorSource::Cli(format!("OSC socket error: {e}")))?;
            sender
                .stream_performance(&performance)
                .map_err(|e| ErrorSource::Cli(format!("OSC send error: {e}")))?;
            return Ok(());
        }
        if flag == "--graph" {
            let (file, dot) = match rest {
                [file] => (file, false),
                [file, format] if format == "dot" => (file, true),
                _ => {
                    return Err(ErrorSource::Cli(
                        "Usage: --graph <entry.carmen> [dot]".into(),
                    ))
                }
            };
            let text = std::fs::read_to_string(file)
                .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            if dot {
                let graph = crate::editor::source_graph_dot(&text)
                    .map_err(|error| ErrorSource::Cli(error.to_string()))?;
                print!("{graph}");
            } else {
                let graph = crate::editor::source_graph(&text)
                    .map_err(|error| ErrorSource::Cli(error.to_string()))?;
                println!("{graph}");
            }
            return Ok(());
        }
        if flag == "--graph-edit" {
            let [file, binding, expression] = rest else {
                return Err(ErrorSource::Cli(
                    "Usage: --graph-edit <entry.carmen> <binding> <expression>".into(),
                ));
            };
            let source = std::fs::read_to_string(file)
                .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            let revised = crate::editor::edit_graph_binding(&source, binding, expression)
                .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            print!("{revised}");
            return Ok(());
        }
        if flag == "--trial-source" {
            let [file, voice, movement, first, last, expression] = rest else {
                return Err(ErrorSource::Cli("Usage: --trial-source <entry.carmen> <player> <movement> <first-bar> <last-bar> <phrase-expression>".into()));
            };
            let integer = |number: &str| {
                number
                    .parse::<usize>()
                    .map_err(|_| ErrorSource::Cli("Use positive movement and bar numbers".into()))
            };
            let text = std::fs::read_to_string(file)
                .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            let candidate = crate::editor::passage_trial_source(
                &text,
                voice,
                integer(movement)?,
                integer(first)?,
                integer(last)?,
                expression,
            )
            .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            let project = ProjectSource::expand(std::path::Path::new(file), candidate.clone())
                .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            let value =
                run(&project.source).map_err(|error| ErrorSource::Cli(error.to_string()))?;
            if !matches!(value, Value::Score(_)) {
                return Err(ErrorSource::Cli("The trial needs a score".into()));
            }
            print!("{candidate}");
            return Ok(());
        }
        if flag == "--eval" {
            let [file, expression] = rest else {
                return Err(ErrorSource::Cli(
                    "Usage: --eval <entry.carmen> <expression>".into(),
                ));
            };
            let value = evaluate_experiment(file, expression, None)?;
            if !matches!(value, Value::Nil) {
                println!("{value}");
            }
            return Ok(());
        }
        if flag == "--audition" {
            let [file, expression, destination] = rest else {
                return Err(ErrorSource::Cli(
                    "Usage: --audition <entry.carmen> <expression> <preview.wav>".into(),
                ));
            };
            let value = evaluate_experiment(file, expression, Some(destination))?;
            let preview = crate::audition::render(&value).map_err(ErrorSource::Cli)?;
            write_export_file(destination, |file| {
                file.write_all(&preview.wav).map_err(|error| {
                    ErrorSource::Cli(error.to_string()).with_span(Span::single(Position::start()))
                })
            })
            .map_err(|error| ErrorSource::Cli(error.to_string()))?;
            if preview.truncated {
                eprintln!("Preview limited to the first 12 seconds.");
            }
            return Ok(());
        }
        if flag == "--compare-cues" {
            return match rest {
                [before, after] => compare_cues(before, after),
                _ => Err(ErrorSource::Cli(
                    "Usage: --compare-cues <before> <after>".into(),
                )),
            };
        }
        if flag == "--midi-clip" {
            let (player, rest) = match rest {
                [selector, player, rest @ ..] if selector == "--player" => {
                    (Some(player.as_str()), rest)
                }
                _ => (None, rest),
            };
            return match rest {
                [start, end, file, output @ ..] if output.len() <= 1 => export_clip(
                    start,
                    end,
                    file,
                    output.first().map(String::as_str),
                    player,
                    &controls,
                ),
                _ => Err(ErrorSource::Cli(
                    "Usage: --midi-clip [--player <name>] <start> <end> <file> [output]".into(),
                )),
            };
        }
        if flag == "--compare-bars" {
            return match rest {
                [before, after] if before != "--movement" => compare_bars(before, after, None),
                [selector, name, before, after] if selector == "--movement" => {
                    compare_bars(before, after, Some(name))
                }
                _ => Err(ErrorSource::Cli(
                    "Usage: --compare-bars [--movement <name>] <before> <after>".into(),
                )),
            };
        }
    }

    if let [_, action, format, rest @ ..] = args.as_slice() {
        if action == "--export" {
            return export_args(format, rest, &controls);
        }
    }

    match args.as_slice() {
        [_] => {
            crate::repl::repl();
            Ok(())
        }
        [program, flag] if matches!(flag.as_str(), "--help" | "-h") => {
            let _ = write_usage(&mut io::stdout(), program);
            Ok(())
        }
        [_, flag] if flag == "--version" || flag == "-V" => {
            let mut output = io::stdout().lock();
            writeln!(output, "carmen {}", env!("CARGO_PKG_VERSION"))
                .map_err(|error| ErrorSource::Cli(error.to_string()))
        }
        [_, flag, rest @ ..] if flag == "--functions" && rest.len() <= 3 => {
            let mut query: Option<&str> = None;
            let mut category: Option<&str> = None;
            let mut index = 0;
            while index < rest.len() {
                if rest[index] == "--category" {
                    let Some(cat) = rest.get(index + 1) else {
                        return Err(ErrorSource::Cli(
                            "Expected a category name after --category".into(),
                        ));
                    };
                    category = Some(cat.as_str());
                    index += 2;
                } else if query.is_none() {
                    query = Some(rest[index].as_str());
                    index += 1;
                } else {
                    return Err(ErrorSource::Cli(format!(
                        "Unexpected argument after --functions: {}",
                        rest[index]
                    )));
                }
            }
            crate::interpreter::builtins::print_functions_with_category(
                query.unwrap_or(""),
                category,
            );
            Ok(())
        }
        [_, flag, name] if flag == "--try" => {
            let source = crate::editor::function_study(name)
                .ok_or_else(|| ErrorSource::Cli(format!("No interactive example for {name}")))?;
            print!("{source}");
            Ok(())
        }
        [_, flag] if flag == "--lsp" => {
            crate::lsp::run().map_err(|error| ErrorSource::Cli(error.to_string()))
        }
        [_, flag] if flag == "--mcp" => {
            crate::mcp::run().map_err(|error| ErrorSource::Cli(error.to_string()))
        }
        [_, flag, input, start, window, hop, count, peaks, grid @ ..]
            if flag == "--spectrum-sequence" =>
        {
            let data_only = matches!(grid, [mode] if mode == "data");
            let grid = if data_only {
                PitchGrid::NearestCent
            } else {
                spectral_grid(grid)?
            };
            let invalid = |_| {
                ErrorSource::Cli(
                    "Expected numeric start, window, step, frame count and peak count".into(),
                )
            };
            let settings = crate::spectrum::SequenceSettings {
                start: start.parse().map_err(invalid)?,
                window: window.parse().map_err(invalid)?,
                hop: hop.parse().map_err(invalid)?,
                frames: count
                    .parse()
                    .map_err(|_| ErrorSource::Cli("Invalid frame count".into()))?,
                peaks: peaks
                    .parse()
                    .map_err(|_| ErrorSource::Cli("Invalid peak count".into()))?,
                quarter_tones: grid == PitchGrid::QuarterTone,
            };
            let frames = crate::spectrum::analyze_sequence(Path::new(input), settings)
                .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
            let source = if data_only {
                crate::spectrum::frame_data_source(&frames)
            } else {
                crate::spectrum::sequence_source(&frames, grid)
            };
            print!("{source}");
            Ok(())
        }
        [_, flag, input, start, seconds, peaks, grid @ ..] if flag == "--spectrum" => {
            let grid = spectral_grid(grid)?;
            let partials = crate::spectrum::analyze_wav(
                std::path::Path::new(input),
                start
                    .parse()
                    .map_err(|_| ErrorSource::Cli("Invalid start time".into()))?,
                seconds
                    .parse()
                    .map_err(|_| ErrorSource::Cli("Invalid window length".into()))?,
                peaks
                    .parse()
                    .map_err(|_| ErrorSource::Cli("Invalid peak count".into()))?,
            )
            .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
            print!("{}", crate::spectrum::chord_source(&partials, grid));
            Ok(())
        }
        [_, filename] if !filename.starts_with("--") => run_file(filename, &controls),
        [_, flag, input] if flag == "--import-scala" => {
            let source = crate::scala::import(Path::new(input))
                .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
            print!("{source}");
            Ok(())
        }
        [_, flag, input] if flag == "--import-musicxml" => {
            let imported = crate::musicxml_import::import_musicxml_file(Path::new(input))
                .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
            for warning in imported.warnings {
                eprintln!("MusicXML import: {warning}");
            }
            print!("{}", imported.source);
            Ok(())
        }
        [_, flag, input] if flag == "--import-midi" => import_midi(input, None),
        [_, flag, option, steps, input] if flag == "--import-midi" && option == "--grid" => {
            let steps = steps
                .parse()
                .map_err(|_| ErrorSource::Cli("Expected an integer MIDI grid size".into()))?;
            import_midi(input, Some(steps))
        }
        [_, flag, rest @ ..] if flag == "--import-audio" => {
            let mut grid: Option<u16> = None;
            let mut tempo: Option<f64> = None;
            let mut idx = 0;
            while idx + 1 < rest.len() {
                match rest[idx].as_str() {
                    "--grid" => {
                        grid = Some(rest[idx + 1].parse().map_err(|_| {
                            ErrorSource::Cli("Expected an integer audio grid size".into())
                        })?);
                        idx += 2;
                    }
                    "--tempo" => {
                        tempo = Some(rest[idx + 1].parse().map_err(|_| {
                            ErrorSource::Cli("Expected a numeric tempo in BPM".into())
                        })?);
                        idx += 2;
                    }
                    _ => break,
                }
            }
            let [input] = &rest[idx..] else {
                return Err(ErrorSource::Cli(
                    "Use --import-audio [--grid <steps>] [--tempo <bpm>] <file>".into(),
                ));
            };
            let imported = crate::audio_import::import_audio_file(Path::new(input), grid, tempo)
                .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
            for warning in imported.warnings {
                eprintln!("Audio import: {warning}");
            }
            print!("{}", imported.source);
            Ok(())
        }
        [_, flag, input] if flag == "--parse" => parse_file(input),
        [_, flag, input] if flag == "--tokenize" => tokenize_file(input),
        [_, flag, input, output @ ..] if flag == "--inspect" && output.len() <= 1 => {
            inspect_file(input, output.first().map(String::as_str))
        }
        _ => {
            let _ = write_usage(&mut io::stderr(), &args[0]);
            Err(ErrorSource::Cli("Invalid command arguments".into()))
        }
    }
}

fn import_midi(input: &str, grid: Option<u16>) -> Result<(), ErrorSource> {
    let imported = crate::midi_import::import_midi_file(Path::new(input), grid)
        .map_err(|error| ErrorSource::Cli(format!("{input}: {error}")))?;
    for warning in imported.warnings {
        eprintln!("MIDI import: {warning}");
    }
    print!("{}", imported.source);
    Ok(())
}

fn spectral_grid(options: &[String]) -> Result<PitchGrid, ErrorSource> {
    match options {
        [] => Ok(PitchGrid::NearestCent),
        [name] if name == "quarter-tone" => Ok(PitchGrid::QuarterTone),
        [name] if name == "eighth-tone" => Ok(PitchGrid::EighthTone),
        _ => Err(ErrorSource::Cli(
            "Choose quarter-tone or eighth-tone for the spectral pitch grid".into(),
        )),
    }
}

/// Prints comprehensive usage information for the CLI.
fn write_usage(out: &mut impl Write, program_name: &str) -> io::Result<()> {
    writeln!(out, "Usage: {program_name} [options] [file]")?;
    writeln!(out)?;
    writeln!(out, "Options:")?;
    writeln!(out, "  -h, --help                  Show this help")?;
    writeln!(out, "  -V, --version               Show the Carmen version")?;
    writeln!(
        out,
        "  --graph <file> [dot]        Print the source graph as JSON or Graphviz DOT"
    )?;
    writeln!(
        out,
        "  --graph-edit <file> <binding> <expression>  Print source with one graph binding revised"
    )?;
    writeln!(
        out,
        "  --trial-source <entry> <player> <movement> <first> <last> <expression>  Preview an edited score source"
    )?;
    writeln!(
        out,
        "  --lsp                       Run the Carmen language server on stdio"
    )?;
    writeln!(
        out,
        "  --import-scala <scale.scl>  Convert a Scala scale to includable Carmen source"
    )?;
    writeln!(
        out,
        "  --mcp                       Run the Carmen MCP server on stdio"
    )?;
    writeln!(
        out,
        "  --functions [query] [--category name]  Search built-in functions and categories"
    )?;
    writeln!(out, "  --parse <file>              Parse file and show AST")?;
    writeln!(
        out,
        "  --tokenize <file>           Tokenize file and show tokens"
    )?;
    writeln!(
        out,
        "  --inspect <file>            Inspect AST (output to stdout)"
    )?;
    writeln!(
        out,
        "  --inspect <file> <output>   Inspect AST (output to file)"
    )?;
    writeln!(
        out,
        "  --import-musicxml <file>    Convert MusicXML to Carmen source (stdout)"
    )?;
    writeln!(
        out,
        "  --import-midi [--grid <steps>] <file>  Convert MIDI to Carmen source (stdout)"
    )?;
    writeln!(
        out,
        "  --import-audio [--grid <steps>] [--tempo <bpm>] <file>  Draft Carmen from audio (stdout)"
    )?;
    writeln!(
        out,
        "  --try <function>            Print an executable example"
    )?;
    writeln!(
        out,
        "  --eval <entry.carmen> <expression>  Evaluate within a project without changing its source"
    )?;
    writeln!(
        out,
        "  --audition <entry.carmen> <expression> <preview.wav>  Render an expression preview"
    )?;
    writeln!(
        out,
        "  --spectrum <wav> <start> <seconds> <peaks> [quarter-tone|eighth-tone]"
    )?;
    writeln!(
        out,
        "  --spectrum-sequence <wav> <start> <window> <step> <frames> <peaks> [quarter-tone|eighth-tone|data]"
    )?;
    writeln!(
        out,
        "  --compare-bars [--movement <name>] <before> <after>  Compare written bars as CSV"
    )?;
    writeln!(
        out,
        "  --compare-cues <before> <after>  Compare picture cue timing as CSV"
    )?;
    writeln!(
        out,
        "  --midi-clip [--player <name>] <start> <end> <file> [output]  Export a passage in whole-note coordinates"
    )?;
    writeln!(
        out,
        "  --set <control>=<integer>   Place before a file or export command to trial a score control"
    )?;
    writeln!(out, "  --export <format> <file>    Export to stdout")?;
    writeln!(out, "  --export <format> <file> <output>  Export to file")?;
    writeln!(
        out,
        "  Export and MIDI clip warnings about omitted expression go to stderr."
    )?;
    writeln!(
        out,
        "  --export <format> --movement <number> <file> [output]  Export one movement"
    )?;
    writeln!(
        out,
        "  --export <format> [--movement <number>] --part <number> <file> [output]  Export one player part"
    )?;
    writeln!(out, "  --export ly|xml --timbre off|performance|technical <file> [output]  Override Spectra notation")?;
    writeln!(
        out,
        "  --export wav [--ring-out-ms 1..1500] [--meter] [--safe-peak | --gain-db -96..0] <file> [output]"
    )?;
    writeln!(
        out,
        "      --meter reports sample peaks on stderr; --safe-peak attenuates to at most -1 dBFS"
    )?;
    writeln!(out)?;
    writeln!(out, "Export formats:")?;
    writeln!(out, "  text                        Plain text format")?;
    writeln!(
        out,
        "  lilypond, ly                LilyPond notation format"
    )?;
    writeln!(
        out,
        "  midi, mid                   Standard MIDI with named part tracks"
    )?;
    writeln!(
        out,
        "  midi-mpe, mpe               MPE (MIDI Polyphonic Expression) MIDI"
    )?;
    writeln!(
        out,
        "  dawproject, bitwig          Bitwig Studio / DAWproject archive"
    )?;
    writeln!(
        out,
        "  musicxml, xml               Editable MusicXML notation"
    )?;
    writeln!(
        out,
        "  wav                         Stereo audio from the built-in renderer"
    )?;
    writeln!(
        out,
        "  cue-sheet                   Cue and rehearsal points as CSV"
    )?;
    writeln!(
        out,
        "  rhythm-analysis             Exact written voice attacks as CSV"
    )?;
    writeln!(
        out,
        "  attack-map                  Voice attacks and shared entrances as SVG"
    )?;
    writeln!(
        out,
        "  texture-analysis            Sounding register and voice density by section as CSV"
    )?;
    writeln!(out)?;
    writeln!(out, "Examples:")?;
    writeln!(
        out,
        "  {program_name} script.carmen             Run carmen script"
    )?;
    writeln!(
        out,
        "  {program_name} --export text score.carmen Export score as text"
    )?;
    writeln!(
        out,
        "  {program_name} --export text score.carmen output.txt  Export to file"
    )?;
    writeln!(
        out,
        "  {program_name} --export lilypond score.carmen Export score as LilyPond"
    )
}

/// Reads the contents of a file and returns it as a string.
///
/// # Arguments
/// * `filename` - Path to the file to read
///
/// # Returns
/// * `Ok(ProjectSource)` - Expanded source after checking the optional output destination
/// * `Err(ErrorSource)` - IO error wrapped in CLI error
fn read_file_source(filename: &str, output: Option<&str>) -> Result<ProjectSource, ErrorSource> {
    let project = ProjectSource::load(Path::new(filename))
        .map_err(|error| ErrorSource::Cli(error.to_string()))?;
    if let Some(path) = output {
        if project
            .contains_file(Path::new(path))
            .map_err(|err| ErrorSource::Cli(format!("{path}: {err}")))?
        {
            return Err(ErrorSource::Cli(format!(
                "Refusing to overwrite project source '{path}'. Choose another output file."
            )));
        }
    }
    Ok(project)
}

fn report_file_error(source: &ProjectSource, error: CarmenError) -> ErrorSource {
    let diagnostic = source.diagnose(error);
    report_source_error(
        diagnostic.source,
        diagnostic.error,
        &diagnostic.path.to_string_lossy(),
    )
}

fn report_source_error(source: &str, error: CarmenError, filename: &str) -> ErrorSource {
    let _ = reporter::report(&mut io::stderr(), source, &error, filename);
    ErrorSource::Cli(String::new())
}

fn evaluate_experiment(
    filename: &str,
    expression: &str,
    output: Option<&str>,
) -> Result<Value, ErrorSource> {
    let project = read_file_source(filename, output)?;
    let report_expression = |error| report_source_error(expression, error, "<expression>");
    let trial =
        crate::editor::experiment_source(&project.source, expression).map_err(report_expression)?;
    run(&trial).map_err(|mut error| {
        // The expression starts on a fresh line outside the project's include map.
        let prefix_lines = project.source.split('\n').count();
        if error.span.start.line <= prefix_lines {
            return report_file_error(&project, error);
        }
        error.span.start.line -= prefix_lines;
        error.span.end.line -= prefix_lines;
        report_expression(error)
    })
}

/// Executes a Carmen script file and prints the result.
///
/// # Arguments
/// * `filename` - Path to the Carmen script file to execute
fn evaluate_file(
    filename: &str,
    controls: &BTreeMap<String, i32>,
    output: Option<&str>,
) -> Result<Value, ErrorSource> {
    let source = read_file_source(filename, output)?;
    let value = if controls.is_empty() {
        run(&source.source)
    } else {
        run_with_controls(&source.source, controls)
    }
    .map_err(|error| report_file_error(&source, error))?;
    for (name, value) in controls {
        eprintln!("Using temporary control {name}={value}");
    }
    Ok(value)
}

fn run_file(filename: &str, controls: &BTreeMap<String, i32>) -> Result<(), ErrorSource> {
    let value = evaluate_file(filename, controls, None)?;
    if !matches!(value, Value::Nil) {
        println!("{value}");
    }
    Ok(())
}

/// Parses a Carmen file and prints the resulting AST in debug format.
///
/// # Arguments
/// * `filename` - Path to the Carmen file to parse
fn parse_file(filename: &str) -> Result<(), ErrorSource> {
    let source = read_file_source(filename, None)?;

    match parse(&source.source) {
        Ok(program) => {
            println!("{program:#?}");
            Ok(())
        }
        Err(error) => Err(report_file_error(&source, error)),
    }
}

/// Tokenizes a Carmen file and prints each token in debug format.
///
/// # Arguments
/// * `filename` - Path to the Carmen file to tokenize
fn tokenize_file(filename: &str) -> Result<(), ErrorSource> {
    let source = read_file_source(filename, None)?;

    match tokenize(&source.source) {
        Ok(tokens) => {
            for token in tokens {
                println!("{token:?}");
            }
            Ok(())
        }
        Err(error) => Err(report_file_error(&source, error)),
    }
}

/// Inspects the AST of a Carmen file and outputs detailed analysis.
///
/// # Arguments
/// * `filename` - Path to the Carmen file to inspect
/// * `output_file` - Optional path to write inspection output (uses stdout if None)
fn inspect_file(filename: &str, output_file: Option<&str>) -> Result<(), ErrorSource> {
    let source = read_file_source(filename, output_file)?;

    let program = parse(&source.source).map_err(|error| report_file_error(&source, error))?;

    match output_file {
        Some(output_path) => match crate::inspect_ast_to_file(&program, output_path) {
            Ok(()) => {
                println!("AST inspection saved to: {output_path}");
                println!(
                    "Analyzed {} statements and {} comments",
                    program.statements.len(),
                    program.comments.len()
                );
                Ok(())
            }
            Err(error) => Err(ErrorSource::Cli(format!(
                "Error writing to file '{output_path}': {error}"
            ))),
        },
        None => {
            let inspection = crate::inspect_ast(&program);
            println!("{inspection}");
            Ok(())
        }
    }
}

#[derive(Default)]
struct ExportOptions {
    movement: Option<usize>,
    part: Option<usize>,
    timbre: Option<TimbreMode>,
    wav: Option<wav::Delivery>,
}

/// Parse a full score, movement or player-part export command.
fn export_args(
    format: &str,
    mut args: &[String],
    controls: &BTreeMap<String, i32>,
) -> Result<(), ErrorSource> {
    const USAGE: &str =
        "Usage: --export <format> [--movement <number>] [--part <number>] [--timbre <mode>] <file> [output]";
    let mut options = ExportOptions::default();
    while let [flag, tail @ ..] = args {
        let (setting, label) = match flag.as_str() {
            "--movement" => (&mut options.movement, "Movement"),
            "--part" => (&mut options.part, "Part"),
            "--meter" | "--ring-out-ms" | "--safe-peak" | "--gain-db" => {
                if !format.eq_ignore_ascii_case("wav") {
                    return Err(ErrorSource::Cli(format!("Use {flag} with --export wav")));
                }
                args = options.wav.get_or_insert_default().parse(flag, tail)?;
                continue;
            }
            "--timbre" => {
                let [mode, remaining @ ..] = tail else {
                    return Err(ErrorSource::Cli(USAGE.into()));
                };
                if options.timbre.is_some() {
                    return Err(ErrorSource::Cli("Use --timbre once per export".into()));
                }
                options.timbre = Some(TimbreMode::parse(mode).map_err(ErrorSource::Cli)?);
                args = remaining;
                continue;
            }
            _ if flag.starts_with("--") => {
                return Err(ErrorSource::Cli(format!("Unknown export option: {flag}")))
            }
            _ => break,
        };
        if setting.is_some() {
            return Err(ErrorSource::Cli(format!("Use {flag} once per export")));
        }
        let [number, remaining @ ..] = tail else {
            return Err(ErrorSource::Cli(format!("Supply a number after {flag}")));
        };
        *setting = Some(
            number
                .parse::<usize>()
                .ok()
                .filter(|number| *number > 0)
                .ok_or_else(|| ErrorSource::Cli(format!("{label} numbers start at 1")))?,
        );
        args = remaining;
    }
    let [input, output @ ..] = args else {
        return Err(ErrorSource::Cli(USAGE.into()));
    };
    if output.len() > 1 {
        return Err(ErrorSource::Cli(format!(
            "Use at most one export output path.\n{USAGE}"
        )));
    }
    if let Some(flag) = output.first().filter(|arg| arg.starts_with("--")) {
        return Err(ErrorSource::Cli(format!(
            "Put export options such as {flag} before the input file"
        )));
    }
    export_file(
        format,
        input,
        output.first().map(String::as_str),
        options,
        controls,
    )
}

fn export_file(
    format_str: &str,
    input_file: &str,
    output_file: Option<&str>,
    options: ExportOptions,
    controls: &BTreeMap<String, i32>,
) -> Result<(), ErrorSource> {
    let ExportOptions {
        movement,
        part,
        timbre,
        wav,
    } = options;
    // Parse and validate the export format
    let format_name = format_str.to_lowercase();
    let format = match format_name.as_str() {
        "text" => Some(ExportFormat::Text),
        "lilypond" | "ly" => Some(ExportFormat::LilyPond),
        "midi" | "mid" => Some(ExportFormat::Midi),
        "midi-mpe" | "mpe" => Some(ExportFormat::MidiMpe),
        "dawproject" | "bitwig" => Some(ExportFormat::Dawproject),
        "musicxml" | "xml" => Some(ExportFormat::MusicXml),
        "wav" => Some(ExportFormat::Wav),
        "cue-sheet" | "rhythm-analysis" | "attack-map" | "texture-analysis" => None,
        _ => {
            return Err(ErrorSource::Cli(format!(
                "Unsupported export format '{format_str}'"
            )));
        }
    };

    if timbre.is_some()
        && !matches!(
            format,
            Some(ExportFormat::MusicXml | ExportFormat::LilyPond)
        )
    {
        return Err(ErrorSource::Cli(
            "Use --timbre with LilyPond or MusicXML".into(),
        ));
    }
    if output_file.is_none()
        && matches!(
            format,
            Some(
                ExportFormat::Midi
                    | ExportFormat::MidiMpe
                    | ExportFormat::Dawproject
                    | ExportFormat::Wav
            )
        )
        && io::stdout().is_terminal()
    {
        return Err(ErrorSource::Cli(format!(
            "Refusing to write binary {format_name} data to a terminal; pass an output file path (e.g. --export {format_name} {input_file} <output>)"
        )));
    }

    let score = read_score(input_file, controls, output_file)?;
    let Some(format) = format else {
        if part.is_some() {
            return Err(ErrorSource::Cli(
                "Use --part with text, LilyPond, MIDI, MusicXML, or WAV".into(),
            ));
        }
        if format_name == "attack-map" {
            let svg =
                crate::analysis::attack_map_svg(&score, movement).map_err(|error| error.source)?;
            return write_output(svg.as_bytes(), output_file);
        }
        if format_name == "texture-analysis" {
            if let Some(number) =
                movement.filter(|number| !(1..=score.timelines().count()).contains(number))
            {
                return Err(ErrorSource::Cli(format!("No movement numbered {number}")));
            }
            let analysis = ScoreAnalysis::from_score(&score).map_err(|error| error.source)?;
            let mut sections = analysis.texture_sections();
            sections.retain(|section| movement.is_none_or(|number| section.movement == number));
            return write_output(
                crate::analysis::texture_csv(&sections).as_bytes(),
                output_file,
            );
        }
        if format_name == "rhythm-analysis" {
            let analysis = ScoreAnalysis::from_score(&score).map_err(|error| error.source)?;
            let scope = movement.map_or(RhythmScope::Score, RhythmScope::Movement);
            let csv = analysis
                .rhythm_csv(scope, None)
                .map_err(|error| error.source)?;
            return write_output(csv.as_bytes(), output_file);
        }
        let (performance, movements) =
            Performance::from_score_with_movements(&score).map_err(|error| error.source)?;
        let points =
            cue_points(&performance, &movements, movement).map_err(|error| error.source)?;
        let csv = cue_sheet_csv(&points, score.name.as_deref().unwrap_or("Score"), None);
        return write_output(csv.as_bytes(), output_file);
    };
    let mut score = if let Some(part) = part {
        let number = match movement {
            Some(number) => number,
            None if score.timelines().count() == 1 => 1,
            None => {
                return Err(ErrorSource::Cli(
                    "Choose a movement with --movement before exporting a player part".into(),
                ))
            }
        };
        score
            .player_part(number, part)
            .map_err(|error| error.source)?
    } else if let Some(number) = movement {
        score
            .movement_score(number)
            .ok_or_else(|| ErrorSource::Cli(format!("No movement numbered {number}")))?
    } else {
        score
    };
    if let Some(mode) = timbre {
        mode.apply(&mut score);
    }

    let entry = std::fs::canonicalize(input_file).ok();
    let project = entry.as_deref().and_then(std::path::Path::parent);
    let result = match wav {
        Some(delivery) => delivery.write(&score, project, output_file),
        None => {
            let output = match output_file {
                Some(path) => ExportOutput::File(path.to_string()),
                None => ExportOutput::Stdout,
            };
            let config = ExportConfig { format, output };
            ExportManager::new()
                .export_score_in_project(&score, &config, project)
                .map(|report| warn_omissions(&report, &config.format))
        }
    };
    if let Err(error) = result {
        return Err(ErrorSource::Cli(format!(
            "Error during export: {}",
            error.source
        )));
    }

    // Print success message if exporting to file
    if let Some(output_path) = output_file {
        println!("Successfully exported to: {output_path}");
    }

    Ok(())
}

fn warn_omissions(report: &DeliveryReport, format: &ExportFormat) {
    for warning in report.omissions(format) {
        eprintln!("Export warning: {warning}");
    }
}

fn read_score(
    filename: &str,
    controls: &BTreeMap<String, i32>,
    output: Option<&str>,
) -> Result<Score, ErrorSource> {
    match evaluate_file(filename, controls, output)? {
        Value::Score(score) => Ok(score),
        other_value => Err(ErrorSource::Cli(format!(
            "Input does not produce a score, got: {}",
            other_value.type_name()
        ))),
    }
}

fn write_output(bytes: &[u8], output: Option<&str>) -> Result<(), ErrorSource> {
    match output {
        Some(path) => {
            write_export_file(path, |file| {
                file.write_all(bytes).map_err(|error| {
                    ErrorSource::Cli(format!("{path}: {error}"))
                        .with_span(Span::single(Position::start()))
                })
            })
            .map_err(|error| error.source)?;
            println!("Successfully exported to: {path}");
            Ok(())
        }
        None => io::stdout()
            .lock()
            .write_all(bytes)
            .map_err(|error| ErrorSource::Cli(error.to_string())),
    }
}

fn compare_bars(before: &str, after: &str, movement: Option<&str>) -> Result<(), ErrorSource> {
    let controls = BTreeMap::new();
    let before = read_score(before, &controls, None)?;
    let after = read_score(after, &controls, None)?;
    let changes = (|| {
        if let Some(name) = movement {
            compare_movement_bars(&before, &after, name)
        } else {
            ScoreAnalysis::from_score(&before)?.changed_bars(&ScoreAnalysis::from_score(&after)?)
        }
    })()
    .map_err(|error| error.source)?;
    match changes {
        ScoreChanges::Bars(changes) => write_output(changed_bars_csv(&changes, movement).as_bytes(), None),
        ScoreChanges::MeterMismatch(at) => Err(ErrorSource::Cli(format!(
            "Meter maps diverge at {at} whole notes from the movement start"
        ))),
        ScoreChanges::StructureMismatch => Err(ErrorSource::Cli(
            "Compare one movement with matching parts, voices, and bar counts. Use --movement <name> for multi-movement scores.".into(),
        )),
    }
}

fn compare_cues(before: &str, after: &str) -> Result<(), ErrorSource> {
    fn read_points(filename: &str) -> Result<Vec<crate::cue_sheet::CuePoint>, ErrorSource> {
        let score = read_score(filename, &BTreeMap::new(), None)?;
        let (performance, movements) =
            Performance::from_score_with_movements(&score).map_err(|error| error.source)?;
        cue_points(&performance, &movements, None).map_err(|error| error.source)
    }
    let before = read_points(before)?;
    let after = read_points(after)?;
    write_output(
        cue_timing_csv(&compare_cue_timing(&before, &after), None).as_bytes(),
        None,
    )
}

fn export_clip(
    start: &str,
    end: &str,
    file: &str,
    output: Option<&str>,
    player: Option<&str>,
    controls: &BTreeMap<String, i32>,
) -> Result<(), ErrorSource> {
    let offset = |text: &str| {
        text.parse::<Fraction>()
            .map(|time| time.to_f64())
            .map_err(|error| {
                ErrorSource::Cli(format!("Invalid whole-note offset '{text}': {error}"))
            })
    };
    let (start, end) = (offset(start)?, offset(end)?);
    if output.is_none() && io::stdout().is_terminal() {
        return Err(ErrorSource::Cli(
            "Refusing to write binary MIDI data to a terminal; pass an output file path".into(),
        ));
    }
    let score = read_score(file, controls, output)?;
    let (bytes, report) =
        MidiExporter::clip_with_report(&score, start, end, player).map_err(|error| error.source)?;
    write_output(&bytes, output)?;
    warn_omissions(&report, &ExportFormat::Midi);
    Ok(())
}
