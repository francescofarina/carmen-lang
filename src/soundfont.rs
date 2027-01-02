//! Project-relative SoundFonts for playback and WAV export.

use crate::ast::{Expression, Literal, SpannedExpression};
use crate::audio::{charge_history, MAX_CONTROLLER_HISTORY, SAMPLE_RATE, SAMPLE_RELEASE};
use crate::common::fraction::Fraction;
use crate::core::{ContextChange, MetadataKey, MetadataValue, MidiEvent, Part, Score};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::performance::{invalid, PerformanceTrack};
use rustysynth::{SoundFont, Synthesizer, SynthesizerSettings};
use std::collections::HashMap;
use std::fs::File;
use std::io::{BufReader, Read};
use std::ops::RangeInclusive;
use std::path::{Component, Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::SystemTime;

const MAX_FONT_BYTES: u64 = 512 * 1024 * 1024;
const MAX_CACHED_BANKS: usize = 6;
const CHUNK_FRAMES: usize = 1024;
const BLOCK: usize = 8;
// rustysynth-ext 1.5: 0.4 Hz chorus. Four cycles align with eight-frame blocks.
const CHORUS_EPOCH: i64 = 10 * SAMPLE_RATE as i64;
const MAX_EXPRESSION_SYNTHS: usize = 8;
const INITIAL_EXPRESSION: u16 = 100 << 7;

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
    pub retire_at: i64,
    pub key: u8,
    pub cents: i16,
    pub velocity: u8,
    pub expression: Option<SampleExpression>,
}

pub(crate) fn expression_release(
    font: &SoundFont,
    choice: Option<&SoundFontChoice>,
    base_program: u8,
    track: &PerformanceTrack,
) -> Result<i64> {
    let mut programs = [false; 128];
    let bank = if let Some(choice) = choice {
        if !(1..=128).contains(&choice.program) {
            return Err(invalid("SoundFont program must be between 1 and 128"));
        }
        programs[usize::from(choice.program - 1)] = true;
        choice.bank
    } else {
        for program in std::iter::once(&base_program).chain(track.programs.values()) {
            let preset = programs
                .get_mut(usize::from(*program))
                .ok_or_else(|| invalid("Invalid MIDI program for sampled expression"))?;
            *preset = true;
        }
        if track.notes.iter().any(|n| n.pizzicato) {
            programs[45] = true;
        }
        0
    };
    let selects_banks = track
        .midi_events
        .iter()
        .any(|(_, event)| matches!(event, MidiEvent::Control(0, _)));
    let mut available = [false; 128];
    for preset in font.get_presets() {
        if preset.get_bank_number() == i32::from(bank) {
            if let Some(slot) = available.get_mut(preset.get_patch_number() as usize) {
                *slot = true;
            }
        }
    }
    let fallback = programs
        .iter()
        .zip(available)
        .any(|(&used, ok)| used && !ok);
    let mut releases = HashMap::new();
    let mut seconds = 0.01_f64;
    for preset in font.get_presets() {
        if !selects_banks
            && !fallback
            && (preset.get_bank_number() != i32::from(bank)
                || programs.get(preset.get_patch_number() as usize) != Some(&true))
        {
            continue;
        }
        for region in preset.get_regions() {
            let factor = f64::from(region.get_release_volume_envelope());
            let id = region.get_instrument_id();
            let release = releases.entry(id).or_insert_with(|| {
                font.get_instruments()[id]
                    .get_regions()
                    .iter()
                    .map(|layer| f64::from(layer.get_release_volume_envelope()))
                    .fold(0.0, f64::max)
            });
            seconds = seconds.max(factor * *release);
        }
    }
    // rustysynth's release is at least 10 ms and may wait for its 2 ms minimum key gate.
    let guard = i64::from(SAMPLE_RATE / 500) + 2 * BLOCK as i64;
    let frames = (seconds * f64::from(SAMPLE_RATE)).ceil() as i64;
    frames
        .checked_add(guard)
        .ok_or_else(|| invalid("The SoundFont release exceeds the audio clock"))
}

#[derive(PartialEq)]
pub(crate) struct SampleExpression {
    divisor: u16,
    levels: Vec<(i64, u16)>,
}

impl SampleExpression {
    pub(crate) const MAX_STEPS: usize = 1_048_576;

    pub(crate) fn prepare(
        points: &[(i64, f64)],
        window: RangeInclusive<i64>,
        first: i64,
        authored_expression: bool,
        history: &mut usize,
        budget: &mut usize,
    ) -> Result<Self> {
        debug_assert!(!points.is_empty() && !window.is_empty());
        debug_assert!(points.windows(2).all(|w| w[0].0 <= w[1].0));
        let headroom = if authored_expression { 100 } else { 127 };
        let mut divisor = 1u16;
        for &(_, gain) in points {
            if !(0.0..=128.0).contains(&gain) {
                return Err(invalid("SoundFont expression must lie between 0 and 128×"));
            }
            let percent = (gain * 100.0).round() as u16;
            divisor = divisor.max(percent.div_ceil(headroom).next_power_of_two());
        }
        let (mut at, last) = window.into_inner();
        let mut levels = Vec::new();
        loop {
            *budget = budget.checked_sub(1).ok_or_else(|| {
                invalid("Too many SoundFont expression steps. Render a shorter section.")
            })?;
            if at < first {
                charge_history(history, 1)?;
            }
            let next = points.partition_point(|&(t, _)| t <= at);
            let gain = match (next.checked_sub(1).map(|i| points[i]), points.get(next)) {
                (Some((s, from)), Some(&(e, to))) if e > s => {
                    from + (to - from) * ((at - s) as f64 / (e - s) as f64)
                }
                (Some((_, value)), _) => value,
                _ => 1.0,
            };
            let value = (gain * 100.0).round() as u16;
            debug_assert!(value <= divisor * headroom);
            if levels.last().is_none_or(|&(_, previous)| previous != value) {
                levels.push((at, value));
            }
            if at == last {
                break;
            }
            at = (at + 512).min(last);
        }
        debug_assert!(!levels.is_empty() && levels.len() <= Self::MAX_STEPS);
        Ok(Self { divisor, levels })
    }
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
    synth: usize,
    number: i32,
    divisor: u16,
    level: u16,
}

enum Lease {
    Shared { cents: i16 },
    Gesture { note: usize, retired: i64 },
}

struct Reservation {
    lease: Lease,
    ends: [i64; 128],
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Pool {
    Shared,
    Gesture(u16),
}

impl Pool {
    fn divisor(self) -> u16 {
        match self {
            Self::Shared => 1,
            Self::Gesture(divisor) => divisor,
        }
    }
}

struct SynthPlan {
    pool: Pool,
    used: usize,
}

impl SynthPlan {
    fn allocate(plans: &mut Vec<Self>, pool: Pool, percussion: bool) -> Result<(usize, i32)> {
        let capacity = if percussion { 1 } else { 15 };
        let index = plans
            .iter()
            .position(|p| p.pool == pool && p.used < capacity)
            .unwrap_or(plans.len());
        if index == plans.len() {
            if pool != Pool::Shared
                && plans.iter().filter(|p| p.pool != Pool::Shared).count() >= MAX_EXPRESSION_SYNTHS
            {
                return Err(invalid(
                    "Too many independent SoundFont expression channels or release tails. Split this part or simplify its gestures.",
                ));
            }
            plans.push(Self { pool, used: 0 });
        }
        let slot = plans[index].used;
        debug_assert!(slot < capacity);
        plans[index].used += 1;
        let number = if percussion {
            9
        } else {
            (slot + usize::from(slot >= 9)) as i32
        };
        debug_assert!((0..16).contains(&number) && (number == 9) == percussion);
        Ok((index, number))
    }
}

enum EventPayload {
    NoteOff {
        slot: usize,
        key: u8,
    },
    Control(SampleControlKind),
    Expression {
        slot: usize,
        level: u16,
    },
    NoteOn {
        slot: usize,
        key: u8,
        cents: i16,
        velocity: u8,
        retire_at: i64,
    },
}

struct Event {
    at: i64,
    priority: u8,
    payload: EventPayload,
}

fn uses_chorus(font: &SoundFont, choice: &SoundFontChoice, controls: &[SampleControl]) -> bool {
    let mut programs = [false; 128];
    programs[usize::from(choice.program - 1)] = true;
    for control in controls {
        match control.kind {
            SampleControlKind::Control(93, 1..) => return true,
            SampleControlKind::Program(p @ 0..=127) => programs[usize::from(p)] = true,
            _ => {}
        }
    }
    font.get_presets().iter().any(|preset| {
        preset.get_bank_number() == i32::from(choice.bank)
            && programs.get(preset.get_patch_number() as usize) == Some(&true)
            && preset.get_regions().iter().any(|region| {
                region.get_chorus_effects_send() > 0.0
                    || font.get_instruments()[region.get_instrument_id()]
                        .get_regions()
                        .iter()
                        .any(|r| r.get_chorus_effects_send() > 0.0)
            })
    })
}

pub(crate) struct SampleTrack {
    choice: SoundFontChoice,
    channels: Vec<Channel>,
    expression: u16,
    pitch: PitchSource,
    events: Vec<Event>,
    origin: i64,
    position: i64,
    next: usize,
    pan: f32,
    synths: Vec<Synthesizer>,
    chorus: Option<(Arc<SoundFont>, SynthesizerSettings)>,
}

enum PitchSource {
    Note,
    Controller,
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
        let chorus = enable_effects && uses_chorus(font, &choice, &controls);
        let origin = notes.first().map_or(0, |n| n.start.min(0));
        let mut events = Vec::with_capacity(notes.len() * 2 + controls.len());
        let mut channels = Vec::<Channel>::new();
        let mut reservations = Vec::<Reservation>::new();
        let mut plans = Vec::new();
        for (index, note) in notes.iter().enumerate() {
            let key = usize::from(note.key);
            let pool = note
                .expression
                .as_ref()
                .map_or(Pool::Shared, |expr| Pool::Gesture(expr.divisor));
            let slot = channels
                .iter()
                .zip(&reservations)
                .position(|(channel, reservation)| {
                    if reservation.ends[key] > note.start {
                        return false;
                    }
                    match (pool, &reservation.lease) {
                        (Pool::Shared, Lease::Shared { cents }) => note.cents == *cents,
                        (
                            Pool::Gesture(divisor),
                            Lease::Gesture {
                                note: owner,
                                retired,
                            },
                        ) => {
                            let prior = &notes[*owner];
                            channel.divisor == divisor
                                && (*retired <= note.start
                                    || (prior.start == note.start
                                        && prior.end == note.end
                                        && prior.cents == note.cents
                                        && prior.expression == note.expression))
                        }
                        _ => false,
                    }
                })
                .unwrap_or(channels.len());
            if slot == channels.len() {
                let (synth, number) = SynthPlan::allocate(&mut plans, pool, choice.bank >= 128)?;
                channels.push(Channel {
                    synth,
                    number,
                    divisor: pool.divisor(),
                    level: 100,
                });
                reservations.push(Reservation {
                    lease: Lease::Shared { cents: note.cents },
                    ends: [i64::MIN; 128],
                });
            }
            debug_assert_eq!(reservations.len(), channels.len());
            let reservation = &mut reservations[slot];
            if let Some(curve) = &note.expression {
                let shared = matches!(reservation.lease, Lease::Gesture { retired, .. }
                    if retired > note.start);
                if !shared {
                    reservation.lease = Lease::Gesture {
                        note: index,
                        retired: note.retire_at,
                    };
                    for &(at, level) in &curve.levels {
                        events.push(Event {
                            at,
                            priority: 1,
                            payload: EventPayload::Expression { slot, level },
                        });
                    }
                }
            }
            reservation.ends[key] = note.end;
            events.push(Event {
                at: note.start,
                priority: 3,
                payload: EventPayload::NoteOn {
                    slot,
                    key: note.key,
                    cents: note.cents,
                    velocity: note.velocity,
                    retire_at: note.retire_at,
                },
            });
            events.push(Event {
                at: note.end,
                priority: 2,
                payload: EventPayload::NoteOff {
                    slot,
                    key: note.key,
                },
            });
        }
        for control in controls {
            events.push(Event {
                at: control.at,
                priority: 0,
                payload: EventPayload::Control(control.kind),
            });
        }
        events.sort_by_key(|event| (event.at, event.priority));
        let mut settings = SynthesizerSettings::new(SAMPLE_RATE as i32);
        settings.block_size = BLOCK;
        settings.enable_reverb_and_chorus = enable_effects;
        let synths = plans
            .iter()
            .map(|plan| {
                let mut synth = Synthesizer::new(font, &settings)
                    .map_err(|error| invalid(error.to_string()))?;
                // The sampler squares expression. Match that law while leaving
                // enough CC11/43 headroom for crescendos above the MIDI ceiling.
                let scale = f32::from(plan.pool.divisor());
                synth.set_master_volume(synth.get_master_volume() * scale * scale);
                Ok(synth)
            })
            .collect::<Result<Vec<_>>>()?;
        let mut track = Self {
            choice,
            channels,
            expression: INITIAL_EXPRESSION,
            pitch: PitchSource::Note,
            events,
            origin,
            position: origin,
            next: 0,
            pan: pan.clamp(-1.0, 1.0),
            synths,
            chorus: chorus.then(|| (Arc::clone(font), settings)),
        };
        track.reset();
        Ok(track)
    }

    fn epoch(&self) -> i64 {
        if self.chorus.is_some() {
            CHORUS_EPOCH
        } else {
            BLOCK as i64
        }
    }

    pub(crate) fn with_history(
        mut self,
        offset: i64,
        lead: usize,
        budget: &mut usize,
    ) -> Result<Self> {
        debug_assert!(offset >= 0 && self.origin >= -offset);
        let epoch = self.epoch();
        let first = (offset + self.origin) / epoch * epoch;
        self.origin = first - offset;
        self.position = self.origin;
        debug_assert!(self.origin <= 0 && self.origin >= -offset);
        let work = usize::try_from(-self.origin)
            .ok()
            .and_then(|length| length.checked_add(lead))
            .and_then(|length| length.checked_mul(self.synths.len()))
            .ok_or_else(|| invalid("Too much SoundFont history to reconstruct"))?;
        charge_history(budget, work)?;
        Ok(self)
    }

    fn address(&self, slot: usize) -> (usize, i32) {
        let lane = &self.channels[slot];
        debug_assert!(lane.synth < self.synths.len() && (0..16).contains(&lane.number));
        (lane.synth, lane.number)
    }

    fn send_expression(&mut self, slot: usize) {
        let lane = &self.channels[slot];
        let denominator = u32::from(lane.divisor) * 100;
        let numerator = u32::from(self.expression) * u32::from(lane.level);
        let scaled = ((numerator + denominator / 2) / denominator) as i32;
        debug_assert!((0..=16383).contains(&scaled));
        let synth = &mut self.synths[lane.synth];
        synth.process_midi_message(lane.number, 0xB0, 11, scaled >> 7);
        synth.process_midi_message(lane.number, 0xB0, 43, scaled & 127);
    }

    fn reset(&mut self) {
        if self.position != self.origin {
            // rustysynth's reset mutes the chorus but retains its LFO phase.
            if let Some((font, settings)) = &self.chorus {
                for synth in &mut self.synths {
                    let master = synth.get_master_volume();
                    *synth =
                        Synthesizer::new(font, settings).expect("validated SoundFont settings");
                    synth.set_master_volume(master);
                }
            }
        }
        self.position = self.origin;
        self.next = 0;
        self.expression = INITIAL_EXPRESSION;
        self.pitch = PitchSource::Note;
        for synth in &mut self.synths {
            synth.reset();
        }
        for slot in 0..self.channels.len() {
            self.channels[slot].level = 100;
            self.send_expression(slot);
            let (index, channel) = self.address(slot);
            let synth = &mut self.synths[index];
            synth.process_midi_message(channel, 0xB0, 0, i32::from(self.choice.bank % 128));
            synth.process_midi_message(channel, 0xC0, i32::from(self.choice.program) - 1, 0);
        }
    }

    pub(crate) fn seek(&mut self, start: usize, budget: &mut usize) -> Result<()> {
        let start = start as i64;
        if start == self.position {
            return Ok(());
        }
        let mut from = if start < self.position {
            self.origin
        } else {
            self.position
        };
        let available = (*budget / self.synths.len().max(1)) as i64;
        if start.saturating_sub(from) > available {
            // A distant cursor may skip silent bars, never the attack of a held key.
            let count = self.events.partition_point(|event| event.at < start);
            if count > MAX_CONTROLLER_HISTORY {
                return Err(invalid(
                    "Too many events to seek. Prepare a shorter passage.",
                ));
            }
            let attack = self.events[..count]
                .iter()
                .find(|event| {
                    matches!(event.payload, EventPayload::NoteOn { retire_at, .. }
                        if retire_at > start - SAMPLE_RELEASE)
                })
                .map_or(start, |event| event.at);
            from = attack - (attack - self.origin).rem_euclid(self.epoch());
        }
        if start.saturating_sub(from) > available {
            return Err(invalid(
                "Too much SoundFont history to seek. Start earlier.",
            ));
        }
        debug_assert!(from >= self.origin && from <= start);
        charge_history(budget, (start - from) as usize * self.synths.len())?;
        if from != self.position {
            self.reset();
            self.position = from;
        }
        Ok(())
    }

    pub(crate) fn mix(&mut self, start: usize, left: &mut [f32], right: &mut [f32], frames: usize) {
        let start = start as i64;
        debug_assert!(self.position <= start);
        debug_assert_eq!(left.len(), right.len());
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
                .filter(|event| event.at <= self.position)
            {
                match event.payload {
                    EventPayload::NoteOff { slot, key } => {
                        let (index, channel) = self.address(slot);
                        self.synths[index].note_off(channel, i32::from(key));
                    }
                    EventPayload::NoteOn {
                        slot,
                        key,
                        cents,
                        velocity,
                        ..
                    } => {
                        if event.at == self.position {
                            let (index, channel) = self.address(slot);
                            let synth = &mut self.synths[index];
                            if matches!(self.pitch, PitchSource::Note) {
                                let offset = (f64::from(cents) * 8192.0 / 200.0).round() as i32;
                                let bend = (8192 + offset).clamp(0, 16383);
                                synth.process_midi_message(channel, 0xE0, bend & 127, bend >> 7);
                            }
                            synth.note_on(channel, i32::from(key), i32::from(velocity));
                        }
                    }
                    EventPayload::Expression { slot, level } => {
                        self.channels[slot].level = level;
                        self.send_expression(slot);
                    }
                    EventPayload::Control(kind) => {
                        match kind {
                            SampleControlKind::Control(11, value) => {
                                self.expression = (u16::from(value) << 7) | (self.expression & 127);
                            }
                            SampleControlKind::Control(43, value) => {
                                self.expression = (self.expression & !127) | u16::from(value);
                            }
                            SampleControlKind::Control(121, _) => {
                                self.expression = 127 << 7;
                                self.pitch = PitchSource::Controller;
                            }
                            SampleControlKind::Bend(_) => self.pitch = PitchSource::Controller,
                            _ => {}
                        }
                        for slot in 0..self.channels.len() {
                            let (index, channel) = self.address(slot);
                            let synth = &mut self.synths[index];
                            match kind {
                                SampleControlKind::Control(11 | 43, _) => {
                                    self.send_expression(slot)
                                }
                                SampleControlKind::Control(cc, val) => {
                                    synth.process_midi_message(
                                        channel,
                                        0xB0,
                                        i32::from(cc),
                                        i32::from(val),
                                    );
                                    if cc == 121 {
                                        self.send_expression(slot);
                                    }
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
            debug_assert!(count > 0 && count <= CHUNK_FRAMES);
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
    fn expression_leases_share_only_identical_gestures_and_reuse_retired_channels() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/fixtures/workspace/audition-test.sf2");
        let font = read_bank(&path).unwrap();
        let build = |notes| {
            SampleTrack::new_with_options(
                &font,
                SoundFontChoice {
                    file: path.clone(),
                    bank: 0,
                    program: 1,
                },
                notes,
                vec![],
                false,
                0.0,
                false,
            )
        };
        let note = |start: i64, key, cents, value| SampleNote {
            start,
            end: start + 128,
            retire_at: start + 2048,
            key,
            cents,
            velocity: 80,
            expression: Some(SampleExpression {
                divisor: 1,
                levels: vec![(start, value)],
            }),
        };
        let track = build(vec![
            note(0, 69, 0, 100),
            note(0, 71, 0, 100),
            note(0, 72, 0, 85),
            note(2047, 74, 0, 90),
            note(2048, 71, 35, 80),
        ])
        .unwrap();
        let slots: Vec<_> = track
            .events
            .iter()
            .filter_map(|event| match event.payload {
                EventPayload::NoteOn { slot, .. } => Some(slot),
                _ => None,
            })
            .collect();
        assert_eq!(slots, [0, 0, 1, 2, 0]);
        assert_eq!(track.synths.len(), 1);
        let capacity = MAX_EXPRESSION_SYNTHS * 15;
        let crowded = |count| (0..count).map(|_| note(0, 69, 0, 100)).collect::<Vec<_>>();
        let mut at_limit = crowded(capacity);
        for _ in 0..16 {
            let mut plain = note(0, 60, 0, 100);
            plain.expression = None;
            at_limit.push(plain);
        }
        let full = build(at_limit).unwrap();
        assert_eq!(full.synths.len(), MAX_EXPRESSION_SYNTHS + 2);
        assert!(full.channels.iter().all(|lane| lane.number != 9));
        let failure = build(crowded(capacity + 1)).err().unwrap();
        assert!(failure
            .to_string()
            .contains("independent SoundFont expression"));
    }

    #[test]
    fn expression_history_and_representation_are_explicitly_bounded() {
        for gain in [f64::NAN, -0.1, 129.0] {
            let (mut history, mut budget) = (10, 10);
            assert!(SampleExpression::prepare(
                &[(0, gain)],
                0..=1,
                0,
                true,
                &mut history,
                &mut budget
            )
            .is_err());
        }
        let (mut history, mut budget) = (1, 2);
        let result = SampleExpression::prepare(
            &[(0, 1.0), (1024, 1.5)],
            0..=1024,
            1,
            true,
            &mut history,
            &mut budget,
        );
        assert!(result
            .err()
            .unwrap()
            .to_string()
            .contains("expression steps"));
        assert_eq!((history, budget), (0, 0));
    }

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
            retire_at: 8820,
            expression: None,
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
