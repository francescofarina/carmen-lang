use crate::Result;
use carmen_lang::core::{EventContent, MusicalEvent, Pitch};
use carmen_lang::{interpreter::Value, run};
use std::collections::HashSet;
use std::fs::{self, OpenOptions};
use std::io::Write;
use std::path::Path;

pub struct AuthoredNote {
    pub id: u32,
    pub event: MusicalEvent,
}

pub fn read_theme(source: &str) -> Result<Vec<AuthoredNote>> {
    let Value::List(notes) = run(source)? else {
        return Err("Expected a list of (source ID, note) pairs".into());
    };
    let mut ids = HashSet::new();
    notes
        .into_iter()
        .map(|note| {
            let Value::Tuple(fields) = note else {
                return Err("Expected a (source ID, note) pair".into());
            };
            let [id, Value::MusicalEvent(event)] = fields.as_slice() else {
                return Err("Expected a (source ID, note) pair".into());
            };
            let id = source_id(id)?;
            if !ids.insert(id) {
                return Err(format!("Duplicate source note ID {id}").into());
            }
            if !matches!(event.content, EventContent::Note(_)) {
                return Err(format!("Source note {id} must contain a single pitch").into());
            }
            Ok(AuthoredNote {
                id,
                event: event.clone(),
            })
        })
        .collect()
}

const CORRECTION_VERSION: u32 = 1;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Correction {
    pub source_id: u32,
    pub pitch: Pitch,
}

impl Correction {
    pub fn from_arguments(id: &str, pitch: &str) -> Result<Self> {
        let source_id = id.parse()?;
        let Value::Pitch(pitch) = run(&format!("{pitch};"))? else {
            return Err("Expected a written pitch with an octave".into());
        };
        Ok(Self { source_id, pitch })
    }

    pub fn save(self, path: &Path) -> Result<()> {
        let Self { source_id, pitch } = self;
        let written_pitch = pitch.to_note_name();
        let mut temporary_name = path.as_os_str().to_os_string();
        temporary_name.push(format!(".{}.tmp", std::process::id()));
        let temporary_path = Path::new(&temporary_name);
        let mut file = OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(temporary_path)?;
        let saved = (|| {
            writeln!(
                file,
                "[{CORRECTION_VERSION}, {source_id}, {written_pitch}];"
            )?;
            file.sync_all()?;
            drop(file);
            fs::rename(temporary_path, path)?;
            Ok(())
        })();
        if saved.is_err() {
            let _ = fs::remove_file(temporary_path);
        }
        saved
    }

    pub fn open(path: &Path) -> Result<Self> {
        let Value::List(fields) = run(&fs::read_to_string(path)?)? else {
            return Err("Expected a saved cello correction".into());
        };
        match fields.as_slice() {
            [Value::Number(version), id, Value::Pitch(pitch)]
                if *version == f64::from(CORRECTION_VERSION) =>
            {
                Ok(Self {
                    source_id: source_id(id)?,
                    pitch: *pitch,
                })
            }
            [Value::Number(version), ..] if *version != f64::from(CORRECTION_VERSION) => {
                Err(format!("Unsupported correction version {version}").into())
            }
            _ => Err(
                "Expected correction fields for version, source note ID, and written pitch".into(),
            ),
        }
    }
}

fn source_id(value: &Value) -> Result<u32> {
    match value {
        Value::Number(value)
            if (0.0..=f64::from(u32::MAX)).contains(value) && value.fract() == 0.0 =>
        {
            Ok(*value as u32)
        }
        _ => Err("Expected a non-negative integer note ID".into()),
    }
}
