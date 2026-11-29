mod midi;
mod project;
mod realization;

use carmen_lang::exporter::{lilypond::LilyPondExporter, Exporter};
use project::{read_theme, Correction};
use realization::{realize, CorrectionStatus};
use std::{env, fs, io, path::Path};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn main() -> Result<()> {
    let arguments: Vec<_> = env::args().skip(1).collect();
    match arguments.as_slice() {
        [flag, path, id, pitch] if flag == "--save-correction" => {
            Correction::from_arguments(id, pitch)?.save(Path::new(path))?;
        }
        [flag, theme, ..] if flag == "--midi" && arguments.len() <= 3 => {
            let correction = arguments.get(2).map(|path| Correction::open(Path::new(path))).transpose()?;
            let (score, _) = realize(read_theme(&fs::read_to_string(theme)?)?, correction);
            use std::io::Write;
            io::stdout().write_all(&midi::export(&score)?)?;
        }
        [theme] | [theme, _] => {
            let correction = arguments.get(1).map(|path| Correction::open(Path::new(path))).transpose()?;
            let (score, status) = realize(read_theme(&fs::read_to_string(theme)?)?, correction);
            match status {
                Some(CorrectionStatus::Applied { source_id, generated, corrected, onset }) => {
                    eprintln!("Cello at {}/{}: source note {source_id} generated {} by transposing down an octave, then corrected to {}", onset.numerator, onset.denominator, generated.to_note_name(), corrected.to_note_name());
                }
                Some(CorrectionStatus::Unresolved(source_id)) => {
                    eprintln!("Unresolved cello correction: source note {source_id} has been removed");
                }
                None => {}
            }
            LilyPondExporter {}.export(&score, &mut io::stdout())?;
        }
        _ => return Err("Usage: canon_lineage [--midi] <theme.carmen> [correction.carmen] or canon_lineage --save-correction <file> <source-note-id> <pitch>".into()),
    }
    Ok(())
}

#[cfg(test)]
mod tests;
