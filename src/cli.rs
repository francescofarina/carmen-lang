//! Command-line interface.
//!
//! This module provides the main CLI entry point and command handlers for:
//! - Running Carmen scripts
//! - Interactive REPL mode
//! - Parsing and tokenizing files
//! - AST inspection
//! - Exporting scores to various formats (text, LilyPond)

use crate::analysis::{
    changed_bars_csv, compare_movement_bars, RhythmScope, ScoreAnalysis, ScoreChanges,
};
use crate::core::Score;
use crate::cue_sheet::{cue_points, cue_sheet_csv};
use crate::performance::Performance;
use crate::project::ProjectSource;
use crate::{
    errors::{reporter, CarmenError, ErrorSource},
    parse, run, tokenize, ExportConfig, ExportFormat, ExportManager, ExportOutput, Value,
};
use std::io::{self, Write};
use std::path::Path;

/// Main CLI entry point that handles all command-line operations.
///
/// This function parses command-line arguments and delegates to appropriate handlers.
/// If any operation fails, it prints an error message and exits with code 1.
pub fn run_cli() {
    if let Err(e) = run_cli_app() {
        eprintln!("Error: {e}");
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
    let args: Vec<String> = std::env::args().collect();

    if let [_, flag, rest @ ..] = args.as_slice() {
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

    if let [_, action, format, selector, rest @ ..] = args.as_slice() {
        if action == "--export" && selector == "--movement" {
            let [number, input, output @ ..] = rest else {
                return Err(ErrorSource::Cli(
                    "Usage: --export <format> --movement <number> <file> [output]".into(),
                ));
            };
            let number = number
                .parse::<usize>()
                .ok()
                .filter(|number| *number > 0)
                .ok_or_else(|| ErrorSource::Cli("Movement numbers start at 1".into()))?;
            if output.len() > 1 {
                return Err(ErrorSource::Cli(
                    "Use at most one export output path".into(),
                ));
            }
            return export_file(
                format,
                input,
                output.first().map(String::as_str),
                Some(number),
            );
        }
    }

    match args.len() {
        1 => {
            crate::repl::repl();
            Ok(())
        }
        2 => {
            let filename = &args[1];
            run_file(filename)
        }
        3 => match args[1].as_str() {
            "--import-musicxml" => {
                let xml = std::fs::read_to_string(&args[2])
                    .map_err(|error| ErrorSource::Cli(format!("{}: {error}", args[2])))?;
                let imported =
                    crate::musicxml_import::import_musicxml(&xml).map_err(ErrorSource::Cli)?;
                for warning in imported.warnings {
                    eprintln!("MusicXML import: {warning}");
                }
                print!("{}", imported.source);
                Ok(())
            }
            "--parse" => {
                let filename = &args[2];
                parse_file(filename)
            }
            "--tokenize" => {
                let filename = &args[2];
                tokenize_file(filename)
            }
            "--inspect" => {
                let filename = &args[2];
                inspect_file(filename, None)
            }
            _ => {
                print_usage(&args[0]);
                Ok(())
            }
        },
        4 => match args[1].as_str() {
            "--inspect" => {
                let input_file = &args[2];
                let output_file = &args[3];
                inspect_file(input_file, Some(output_file))
            }
            "--export" => {
                let format = &args[2];
                let input_file = &args[3];
                export_file(format, input_file, None, None)
            }
            _ => {
                print_usage(&args[0]);
                Ok(())
            }
        },
        5 => match args[1].as_str() {
            "--export" => {
                let format = &args[2];
                let input_file = &args[3];
                let output_file = &args[4];
                export_file(format, input_file, Some(output_file), None)
            }
            _ => {
                print_usage(&args[0]);
                Ok(())
            }
        },
        _ => {
            print_usage(&args[0]);
            Ok(())
        }
    }
}

/// Prints comprehensive usage information for the CLI.
fn print_usage(program_name: &str) {
    eprintln!("Usage: {program_name} [options] [file]");
    eprintln!();
    eprintln!("Options:");
    eprintln!("  --parse <file>              Parse file and show AST");
    eprintln!("  --tokenize <file>           Tokenize file and show tokens");
    eprintln!("  --inspect <file>            Inspect AST (output to stdout)");
    eprintln!("  --inspect <file> <output>   Inspect AST (output to file)");
    eprintln!("  --import-musicxml <file>    Convert MusicXML to Carmen source (stdout)");
    eprintln!("  --compare-bars [--movement <name>] <before> <after>  Compare written bars as CSV");
    eprintln!("  --export <format> <file>    Export to stdout");
    eprintln!("  --export <format> <file> <output>  Export to file");
    eprintln!("  --export <format> --movement <number> <file> [output]  Export one movement");
    eprintln!();
    eprintln!("Export formats:");
    eprintln!("  text                        Plain text format");
    eprintln!("  lilypond, ly                LilyPond notation format");
    eprintln!("  midi, mid                   Standard MIDI with named part tracks");
    eprintln!("  musicxml, xml               Editable MusicXML notation");
    eprintln!("  cue-sheet                   Cue and rehearsal points as CSV");
    eprintln!("  rhythm-analysis             Exact written voice attacks as CSV");
    eprintln!();
    eprintln!("Examples:");
    eprintln!("  {program_name} script.carmen             Run carmen script");
    eprintln!("  {program_name} --export text score.carmen Export score as text");
    eprintln!("  {program_name} --export text score.carmen output.txt  Export to file");
    eprintln!("  {program_name} --export lilypond score.carmen Export score as LilyPond");
}

/// Reads the contents of a file and returns it as a string.
///
/// # Arguments
/// * `filename` - Path to the file to read
///
/// # Returns
/// * `Ok(String)` - File contents as a string
/// * `Err(ErrorSource)` - IO error wrapped in CLI error
fn read_file_source(filename: &str) -> Result<ProjectSource, ErrorSource> {
    ProjectSource::load(Path::new(filename)).map_err(|error| ErrorSource::Cli(error.to_string()))
}

fn report_file_error(source: &ProjectSource, error: CarmenError) -> ErrorSource {
    let diagnostic = source.diagnose(error);
    let _ = reporter::report(
        &mut io::stderr(),
        diagnostic.source,
        &diagnostic.error,
        &diagnostic.path.to_string_lossy(),
    );
    ErrorSource::Cli(String::new())
}

/// Executes a Carmen script file and prints the result.
///
/// # Arguments
/// * `filename` - Path to the Carmen script file to execute
fn run_file(filename: &str) -> Result<(), ErrorSource> {
    let source = read_file_source(filename)?;

    match run(&source.source) {
        Ok(value) => {
            if !matches!(value, Value::Nil) {
                println!("{value}");
            }
            Ok(())
        }
        Err(error) => Err(report_file_error(&source, error)),
    }
}

/// Parses a Carmen file and prints the resulting AST in debug format.
///
/// # Arguments
/// * `filename` - Path to the Carmen file to parse
fn parse_file(filename: &str) -> Result<(), ErrorSource> {
    let source = read_file_source(filename)?;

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
    let source = read_file_source(filename)?;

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
    let source = read_file_source(filename)?;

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

/// Exports a Carmen score to various formats.
///
/// The input file must evaluate to a Score value when interpreted.
///
/// # Arguments
/// * `format_str` - Export format ("text", "lilypond", or "ly")
/// * `input_file` - Path to the Carmen file containing the score
/// * `output_file` - Optional output file path (uses stdout if None)
fn export_file(
    format_str: &str,
    input_file: &str,
    output_file: Option<&str>,
    movement: Option<usize>,
) -> Result<(), ErrorSource> {
    // Parse and validate the export format
    let format_name = format_str.to_lowercase();
    let format = match format_name.as_str() {
        "text" => Some(ExportFormat::Text),
        "lilypond" | "ly" => Some(ExportFormat::LilyPond),
        "midi" | "mid" => Some(ExportFormat::Midi),
        "musicxml" | "xml" => Some(ExportFormat::MusicXml),
        "cue-sheet" | "rhythm-analysis" => None,
        _ => {
            return Err(ErrorSource::Cli(format!(
                "Unsupported export format '{format_str}'"
            )));
        }
    };

    let score = read_score(input_file)?;
    let Some(format) = format else {
        if format_name == "rhythm-analysis" {
            let analysis = ScoreAnalysis::from_score(&score).map_err(|error| error.source)?;
            let scope = movement.map_or(RhythmScope::Score, RhythmScope::Movement);
            let csv = analysis
                .rhythm_csv(scope, None)
                .map_err(|error| error.source)?;
            return write_csv(&csv, output_file);
        }
        let (performance, movements) =
            Performance::from_score_with_movements(&score).map_err(|error| error.source)?;
        let points =
            cue_points(&performance, &movements, movement).map_err(|error| error.source)?;
        let csv = cue_sheet_csv(&points, score.name.as_deref().unwrap_or("Score"), None);
        return write_csv(&csv, output_file);
    };
    let score = if let Some(number) = movement {
        score
            .movement_score(number)
            .ok_or_else(|| ErrorSource::Cli(format!("No movement numbered {number}")))?
    } else {
        score
    };

    // Configure the export operation
    let output = match output_file {
        Some(path) => ExportOutput::File(path.to_string()),
        None => ExportOutput::Stdout,
    };

    let config = ExportConfig { format, output };

    // Perform the export using the configured manager
    let manager = ExportManager::new();
    if let Err(error) = manager.export_score(&score, &config) {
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

fn read_score(filename: &str) -> Result<Score, ErrorSource> {
    let source = read_file_source(filename)?;
    let mut interpreter = crate::Interpreter::new();
    match crate::run_with_interpreter(&mut interpreter, &source.source) {
        Ok(Value::Score(score)) => Ok(score),
        Ok(other_value) => Err(ErrorSource::Cli(format!(
            "Input does not produce a score, got: {}",
            other_value.type_name()
        ))),
        Err(error) => Err(report_file_error(&source, error)),
    }
}

fn write_csv(csv: &str, output: Option<&str>) -> Result<(), ErrorSource> {
    match output {
        Some(path) => std::fs::write(path, csv)
            .map(|()| println!("Successfully exported to: {path}"))
            .map_err(|error| ErrorSource::Cli(format!("{path}: {error}"))),
        None => io::stdout()
            .lock()
            .write_all(csv.as_bytes())
            .map_err(|error| ErrorSource::Cli(error.to_string())),
    }
}

fn compare_bars(before: &str, after: &str, movement: Option<&str>) -> Result<(), ErrorSource> {
    let before = read_score(before)?;
    let after = read_score(after)?;
    let changes = (|| {
        if let Some(name) = movement {
            compare_movement_bars(&before, &after, name)
        } else {
            ScoreAnalysis::from_score(&before)?.changed_bars(&ScoreAnalysis::from_score(&after)?)
        }
    })()
    .map_err(|error| error.source)?;
    match changes {
        ScoreChanges::Bars(changes) => write_csv(&changed_bars_csv(&changes, movement), None),
        ScoreChanges::MeterMismatch(at) => Err(ErrorSource::Cli(format!(
            "Meter maps diverge at {at} whole notes from the movement start"
        ))),
        ScoreChanges::StructureMismatch => Err(ErrorSource::Cli(
            "Compare one movement with matching parts, voices, and bar counts. Use --movement <name> for multi-movement scores.".into(),
        )),
    }
}
