//! Project-relative SoundFonts for playback and WAV export.

use crate::ast::{Expression, Literal, SpannedExpression};
use crate::audio::SAMPLE_RATE;
use crate::common::fraction::Fraction;
use crate::core::{ContextChange, MetadataKey, MetadataValue, MidiEvent, Part, Score};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::performance::invalid;
use rustysynth::{SoundFont, Synthesizer, SynthesizerSettings};
use std::collections::HashMap;
use std::fs::File;
use std::io::{BufReader, Read};
use std::path::{Component, Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::SystemTime;

const MAX_FONT_BYTES: u64 = 512 * 1024 * 1024;
const MAX_CACHED_BANKS: usize = 6;
const CHUNK_FRAMES: usize = 1024;
const BLOCK: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SoundFontChoice {
    pub file: PathBuf,
    pub bank: u8,
    /// A 1-based SoundFont preset program.
    pub program: u8,
}

pub(crate) struct Assignment {
    movement: usize,
    player: String,
    choice: InstrumentChoice,
    span: Span,
}

enum InstrumentChoice {
    SoundFont(Option<SoundFontChoice>),
    Program(u8),
}

pub(crate) fn assignment(key: &str, value: &SpannedExpression) -> Result<Assignment> {
    let usage = || {
        let message = if key == "midi_program" {
            "Use @midi_program (movement, \"player\", program). Movement starts at 1 and program ranges from 1 to 128."
        } else {
            "Use @soundfont (movement, \"player\", \"relative file.sf2\", bank, program) or @soundfont (movement, \"player\", \"\") for built-in sound. Movement and program start at 1. Banks range from 0 to 255."
        };
        ErrorSource::Music(message.into()).with_span(value.span)
    };
    let Expression::Tuple { elements } = &value.node else {
        return Err(usage());
    };
    let [movement, player, path, numbers @ ..] = elements.as_slice() else {
        return Err(usage());
    };
    let Expression::Literal(Literal::Number(movement)) = movement.node else {
        return Err(usage());
    };
    let Expression::Literal(Literal::String(player)) = &player.node else {
        return Err(usage());
    };
    if player.is_empty() || movement.fract() != 0.0 || !(1.0..=u32::MAX.into()).contains(&movement)
    {
        return Err(usage());
    }
    let choice = match (key, &path.node, numbers) {
        ("midi_program", Expression::Literal(Literal::Number(program)), [])
            if program.fract() == 0.0 && (1.0..=128.0).contains(program) =>
        {
            InstrumentChoice::Program(*program as u8)
        }
        ("soundfont", Expression::Literal(Literal::String(path)), []) if path.is_empty() => {
            InstrumentChoice::SoundFont(None)
        }
        ("soundfont", Expression::Literal(Literal::String(path)), [bank, program]) => {
            let Expression::Literal(Literal::Number(bank)) = bank.node else {
                return Err(usage());
            };
            let Expression::Literal(Literal::Number(program)) = program.node else {
                return Err(usage());
            };
            let file = PathBuf::from(path);
            if !valid_relative_font(&file)
                || path.contains(['\0', '\\'])
                || bank.fract() != 0.0
                || !(0.0..=255.0).contains(&bank)
                || program.fract() != 0.0
                || !(1.0..=128.0).contains(&program)
            {
                return Err(usage());
            }
            InstrumentChoice::SoundFont(Some(SoundFontChoice {
                file,
                bank: bank as u8,
                program: program as u8,
            }))
        }
        _ => return Err(usage()),
    };
    Ok(Assignment {
        movement: movement as usize,
        player: player.clone(),
        choice,
        span: value.span,
    })
}

/// The identity used by a SoundFont assignment and displayed in Studio.
pub fn player_name(part: &Part, index: usize) -> std::borrow::Cow<'_, str> {
    part.player_id()
        .or(part.name.as_deref())
        .or(part.instrument.as_deref())
        .map_or_else(|| format!("Part {}", index + 1).into(), Into::into)
}

pub(crate) fn assign(score: &mut Score, assignments: Vec<Assignment>) -> Result<()> {
    for assignment in assignments {
        let bad_target = || {
            ErrorSource::Music(format!(
            "Instrument assignment needs one player named '{}' in movement {}. Use @player to distinguish duplicate names.",
            assignment.player, assignment.movement,
        )).with_span(assignment.span)
        };
        let timeline = score
            .timeline
            .iter_mut()
            .chain(
                score
                    .movements
                    .iter_mut()
                    .map(|movement| &mut movement.timeline),
            )
            .nth(assignment.movement - 1)
            .ok_or_else(bad_target)?;
        let mut parts = timeline
            .parts
            .iter_mut()
            .enumerate()
            .filter(|(index, part)| player_name(part, *index) == assignment.player);
        let (_, part) = parts.next().ok_or_else(bad_target)?;
        if parts.next().is_some() {
            return Err(bad_target());
        }
        part.context_changes
            .retain(|change| change.key != MetadataKey::SoundFont);
        let (key, value) = match assignment.choice {
            InstrumentChoice::SoundFont(Some(choice)) => (
                MetadataKey::SoundFont,
                MetadataValue::SoundFont(Box::new(choice)),
            ),
            InstrumentChoice::SoundFont(None) => continue,
            InstrumentChoice::Program(program) => {
                part.context_changes.retain(|change| {
                    change.key != MetadataKey::MidiProgram
                        && !matches!(change.value, MetadataValue::MidiEvent(at, MidiEvent::Program(_)) if at.numerator == 0)
                });
                (
                    MetadataKey::MidiProgram,
                    MetadataValue::Number(f64::from(program)),
                )
            }
        };
        part.add_context_change(ContextChange {
            key,
            value,
            time_offset: Fraction::new(0, 1),
        });
    }
    Ok(())
}

fn is_sf2(file: &Path) -> bool {
    file.extension()
        .and_then(|value| value.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("sf2"))
}

fn valid_relative_font(file: &Path) -> bool {
    is_sf2(file)
        && file
            .components()
            .all(|part| matches!(part, Component::Normal(_) | Component::CurDir))
}

struct CachedBank {
    path: PathBuf,
    len: u64,
    modified: SystemTime,
    font: Arc<SoundFont>,
}

pub(crate) fn read_bank(path: &Path) -> Result<Arc<SoundFont>> {
    static RECENT_BANK: Mutex<Vec<CachedBank>> = Mutex::new(Vec::new());
    let failure = |reason: &dyn std::fmt::Display| {
        invalid(format!("SoundFont '{}': {reason}", path.display()))
    };
    if !is_sf2(path) {
        return Err(failure(&"choose a SoundFont 2 (.sf2) file"));
    }
    let metadata = path.metadata().map_err(|error| failure(&error))?;
    if !metadata.is_file() || !(12..=MAX_FONT_BYTES).contains(&metadata.len()) {
        return Err(failure(
            &"expected a readable .sf2 file no larger than 512 MiB",
        ));
    }
    let modified = metadata.modified().map_err(|error| failure(&error))?;
    {
        let mut cache = RECENT_BANK
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        if let Some(pos) = cache.iter().position(|bank| {
            bank.path == path && bank.len == metadata.len() && bank.modified == modified
        }) {
            let entry = cache.remove(pos);
            let font = entry.font.clone();
            cache.push(entry);
            return Ok(font);
        }
    }
    let file = File::open(path).map_err(|error| failure(&error))?;
    let mut reader = BufReader::new(file.take(metadata.len()));
    let font = Arc::new(SoundFont::new(&mut reader).map_err(|error| failure(&error))?);
    let mut cache = RECENT_BANK
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    cache.retain(|bank| bank.path != path);
    while cache.len() > MAX_CACHED_BANKS - 1 {
        cache.remove(0);
    }
    cache.push(CachedBank {
        path: path.into(),
        len: metadata.len(),
        modified,
        font: font.clone(),
    });
    Ok(font)
}

/// List the supported programs of a locally selected .sf2 file.
pub fn presets(path: &Path) -> Result<Vec<(u8, u8, String)>> {
    let mut presets: Vec<_> = read_bank(path)?
        .get_presets()
        .iter()
        .filter_map(|preset| {
            let bank = u8::try_from(preset.get_bank_number()).ok()?;
            let program = u8::try_from(preset.get_patch_number())
                .ok()?
                .checked_add(1)?;
            (program <= 128).then(|| (bank, program, preset.get_name().to_owned()))
        })
        .collect();
    presets.sort();
    presets.dedup_by_key(|(bank, program, _)| (*bank, *program));
    Ok(presets)
}

pub(crate) fn project_bank(
    root: Option<&Path>,
    choice: &SoundFontChoice,
    banks: &mut HashMap<PathBuf, Arc<SoundFont>>,
) -> Result<Arc<SoundFont>> {
    if let Some(font) = banks.get(&choice.file) {
        return Ok(font.clone());
    }
    let root =
        root.ok_or_else(|| invalid("Save the score in a project folder to load its SoundFont"))?;
    let root = root
        .canonicalize()
        .map_err(|error| invalid(format!("Could not read the score folder: {error}")))?;
    if !valid_relative_font(&choice.file) {
        return Err(invalid("Use a project-relative .sf2 path"));
    }
    let path = root.join(&choice.file).canonicalize().map_err(|error| {
        invalid(format!(
            "Could not open SoundFont '{}': {error}",
            choice.file.display()
        ))
    })?;
    if !path.starts_with(&root) {
        return Err(invalid("The SoundFont must stay inside the score folder"));
    }
    let font = read_bank(&path)?;
    banks.insert(choice.file.clone(), font.clone());
    Ok(font)
}

pub(crate) struct SampleNote {
    pub start: i64,
    pub end: i64,
    pub key: u8,
    pub cents: i16,
    pub velocity: u8,
}

#[derive(Clone, Copy)]
pub(crate) enum SampleControlKind {
    Control(u8, u8),
    Bend(i16),
    Program(u8),
}

#[derive(Clone, Copy)]
pub(crate) struct SampleControl {
    pub at: i64,
    pub kind: SampleControlKind,
}

struct Channel {
    cents: i16,
    ends: [i64; 128],
}

enum EventPayload {
    NoteOff { slot: usize, key: u8 },
    Control(SampleControlKind),
    NoteOn { slot: usize, key: u8, velocity: u8 },
}

struct Event {
    at: i64,
    priority: u8,
    payload: EventPayload,
}

pub(crate) struct SampleTrack {
    choice: SoundFontChoice,
    channels: Vec<Channel>,
    events: Vec<Event>,
    origin: i64,
    position: i64,
    next: usize,
    pan: f32,
    synths: Vec<Synthesizer>,
}

impl SampleTrack {
    pub(crate) fn new_with_options(
        font: &Arc<SoundFont>,
        mut choice: SoundFontChoice,
        notes: Vec<SampleNote>,
        controls: Vec<SampleControl>,
        enable_effects: bool,
        pan: f32,
        allow_preset_fallback: bool,
    ) -> Result<Self> {
        let has_preset = |bank: u8, program: u8| {
            font.get_presets().iter().any(|p| {
                p.get_bank_number() == i32::from(bank)
                    && p.get_patch_number() + 1 == i32::from(program)
            })
        };
        if !has_preset(choice.bank, choice.program) {
            if !allow_preset_fallback {
                return Err(invalid(format!(
                    "SoundFont '{}' has no bank {}, program {}",
                    choice.file.display(),
                    choice.bank,
                    choice.program
                )));
            }
            if has_preset(0, 1) {
                choice.bank = 0;
                choice.program = 1;
            } else if let Some(preset) = font.get_presets().iter().find(|p| {
                p.get_bank_number() >= 0
                    && p.get_bank_number() <= 255
                    && (0..128).contains(&p.get_patch_number())
            }) {
                choice.bank = preset.get_bank_number() as u8;
                choice.program = (preset.get_patch_number() + 1) as u8;
            } else {
                return Err(invalid(format!(
                    "SoundFont '{}' has no playable presets",
                    choice.file.display()
                )));
            }
        }
        let mut events = Vec::with_capacity(notes.len() * 2 + controls.len());
        let mut channels = Vec::<Channel>::new();
        for note in notes {
            let key = usize::from(note.key);
            let slot = channels
                .iter()
                .position(|channel| channel.cents == note.cents && channel.ends[key] <= note.start)
                .unwrap_or_else(|| {
                    channels.push(Channel {
                        cents: note.cents,
                        ends: [i64::MIN; 128],
                    });
                    channels.len() - 1
                });
            channels[slot].ends[key] = note.end;
            events.push(Event {
                at: note.start,
                priority: 2,
                payload: EventPayload::NoteOn {
                    slot,
                    key: note.key,
                    velocity: note.velocity,
                },
            });
            events.push(Event {
                at: note.end,
                priority: 0,
                payload: EventPayload::NoteOff {
                    slot,
                    key: note.key,
                },
            });
        }
        for control in controls {
            events.push(Event {
                at: control.at,
                priority: 1,
                payload: EventPayload::Control(control.kind),
            });
        }
        events.sort_by_key(|event| (event.at, event.priority));
        let origin = events.first().map_or(0, |event| event.at.min(0));
        let mut settings = SynthesizerSettings::new(SAMPLE_RATE as i32);
        settings.block_size = BLOCK;
        settings.enable_reverb_and_chorus = enable_effects;
        let count = channels
            .len()
            .div_ceil(if choice.bank < 128 { 15 } else { 1 });
        let synths = (0..count)
            .map(|_| Synthesizer::new(font, &settings).map_err(|error| invalid(error.to_string())))
            .collect::<Result<Vec<_>>>()?;
        let mut track = Self {
            choice,
            channels,
            events,
            origin,
            position: origin,
            next: 0,
            pan: pan.clamp(-1.0, 1.0),
            synths,
        };
        track.reset();
        Ok(track)
    }

    fn address(&self, slot: usize) -> (usize, i32) {
        if self.choice.bank >= 128 {
            (slot, 9)
        } else {
            let channel = slot % 15;
            (slot / 15, (channel + usize::from(channel >= 9)) as i32)
        }
    }

    fn reset(&mut self) {
        self.position = self.origin;
        self.next = 0;
        for synth in &mut self.synths {
            synth.reset();
        }
        for (slot, state) in self.channels.iter().enumerate() {
            let (index, channel) = self.address(slot);
            let synth = &mut self.synths[index];
            synth.process_midi_message(channel, 0xB0, 0, i32::from(self.choice.bank % 128));
            synth.process_midi_message(channel, 0xC0, i32::from(self.choice.program) - 1, 0);
            synth.process_midi_message(channel, 0xB0, 11, 100);
            let bend =
                (8192 + (f64::from(state.cents) * 8192.0 / 200.0).round() as i32).clamp(0, 16383);
            synth.process_midi_message(channel, 0xE0, bend & 127, bend >> 7);
        }
    }

    pub(crate) fn mix(&mut self, start: usize, left: &mut [f32], right: &mut [f32], frames: usize) {
        let start = start as i64;
        if start < self.position {
            self.reset();
        }
        let (l_gain, r_gain) = if self.pan.abs() > 1e-4 {
            let p = (self.pan + 1.0) * 0.5;
            (
                ((1.0 - p).sqrt() * std::f32::consts::SQRT_2).min(1.15),
                (p.sqrt() * std::f32::consts::SQRT_2).min(1.15),
            )
        } else {
            (1.0, 1.0)
        };
        let mut scratch_l = [0.0; CHUNK_FRAMES];
        let mut scratch_r = [0.0; CHUNK_FRAMES];
        let end = start + left.len() as i64;
        while self.position < end {
            while let Some(event) = self
                .events
                .get(self.next)
                .filter(|event| event.at == self.position)
            {
                match event.payload {
                    EventPayload::NoteOff { slot, key } => {
                        let (index, channel) = self.address(slot);
                        self.synths[index].note_off(channel, i32::from(key));
                    }
                    EventPayload::NoteOn {
                        slot,
                        key,
                        velocity,
                    } => {
                        let (index, channel) = self.address(slot);
                        self.synths[index].note_on(channel, i32::from(key), i32::from(velocity));
                    }
                    EventPayload::Control(kind) => {
                        for slot in 0..self.channels.len() {
                            let (index, channel) = self.address(slot);
                            let synth = &mut self.synths[index];
                            match kind {
                                SampleControlKind::Control(cc, val) => {
                                    synth.process_midi_message(
                                        channel,
                                        0xB0,
                                        i32::from(cc),
                                        i32::from(val),
                                    );
                                }
                                SampleControlKind::Bend(val) => {
                                    let raw = (i32::from(val) + 8192).clamp(0, 16383);
                                    synth.process_midi_message(channel, 0xE0, raw & 127, raw >> 7);
                                }
                                SampleControlKind::Program(prog) => {
                                    synth.process_midi_message(channel, 0xC0, i32::from(prog), 0);
                                }
                            }
                        }
                    }
                }
                self.next += 1;
            }
            let next = self
                .events
                .get(self.next)
                .map_or(end, |event| event.at.min(end));
            let block_end = if self.position < start {
                next.min(start)
            } else {
                next
            };
            let count = ((block_end - self.position) as usize).min(CHUNK_FRAMES);
            for synth in &mut self.synths {
                synth.render(&mut scratch_l[..count], &mut scratch_r[..count]);
                if self.position >= start {
                    let offset = (self.position - start) as usize;
                    for index in 0..count {
                        let frame = self.position as usize + index;
                        let edge = ((frame + 1).min(frames - frame - 1) as f32 / 160.0).min(1.0);
                        left[offset + index] += scratch_l[index] * edge * l_gain;
                        right[offset + index] += scratch_r[index] * edge * r_gain;
                    }
                }
            }
            self.position += count as i64;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sample_track_strict_vs_fallback_and_pan() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/workspace/audition-test.sf2");
        let font = read_bank(&path).unwrap();
        let missing = SoundFontChoice {
            file: path.clone(),
            bank: 0,
            program: 41,
        };
        assert!(SampleTrack::new_with_options(
            &font,
            missing.clone(),
            Vec::new(),
            Vec::new(),
            false,
            0.0,
            false
        )
        .is_err());
        let note = || SampleNote {
            start: 0,
            end: 8820,
            key: 69,
            cents: 0,
            velocity: 100,
        };
        let mut track = SampleTrack::new_with_options(
            &font,
            missing,
            vec![note()],
            Vec::new(),
            false,
            -0.5,
            true,
        )
        .unwrap();
        assert_eq!((track.choice.bank, track.choice.program), (0, 1));
        let mut l = vec![0.0; 2205];
        let mut r = vec![0.0; 2205];
        track.mix(0, &mut l, &mut r, 8820);
        let energy_l: f32 = l.iter().map(|s| s * s).sum();
        let energy_r: f32 = r.iter().map(|s| s * s).sum();
        assert!(
            energy_l > energy_r * 2.0,
            "expected left pan bias: L={energy_l}, R={energy_r}"
        );
    }
}
