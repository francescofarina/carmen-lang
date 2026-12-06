//! The timed notes and shared clock used for audition and MIDI export.

use crate::common::fraction::Fraction;
use crate::core::{
    context::{measures, rehearsal_marks, timeline_settings, Measure, MeterMap},
    Attribute, Chord, Cue, Duration, Dynamic, EventContent, MetadataKey, MetadataValue, MidiEvent,
    MusicalEvent, NoteSource, Part, Pitch, Score, Timeline,
};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Position, Result, Span};
use crate::interpreter::Value;
use std::collections::{BTreeMap, BTreeSet};
use std::ops::{Range, RangeInclusive};

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};

pub struct Performance {
    pub length: Fraction,
    pub tracks: Vec<PerformanceTrack>,
    pub tempos: BTreeMap<Fraction, u32>,
    pub meters: BTreeMap<Fraction, (u32, u32)>,
}

#[derive(Clone)]
pub struct PerformanceTrack {
    pub name: String,
    pub channel: Option<u8>,
    pub notes: Vec<PerformanceNote>,
    pub programs: BTreeMap<Fraction, u8>,
    pub midi_events: Vec<(Fraction, MidiEvent)>,
}

#[derive(Clone)]
pub struct PerformanceNote {
    pub start: Fraction,
    pub end: Fraction,
    /// Audible release in whole notes. The written duration still ends at `end`.
    pub sounding_end: Fraction,
    pub pitch: Pitch,
    pub midi: u8,
    pub velocity: u8,
    pub source: Option<Box<NoteSource>>,
}

/// An evaluated movement, with whole-note coordinates in the containing performance.
pub struct PerformanceMovement {
    pub name: String,
    pub range: Range<Fraction>,
    pub tracks: Range<usize>,
    /// Named form locations in whole notes from the start of this movement.
    pub rehearsal_marks: BTreeMap<Fraction, Vec<String>>,
    pub cue: Option<Cue>,
    pub(crate) meter: MeterMap,
    pub pickup: Option<Fraction>,
}

impl PerformanceMovement {
    /// Resolve inclusive, one-based movement-local bars to an exact audition span.
    ///
    /// # Errors
    /// Reports invalid bar numbers, meter or unrepresentable timing.
    pub fn bar_range(&self, bars: RangeInclusive<usize>) -> Result<Range<Fraction>> {
        if bars.is_empty() || *bars.start() == 0 {
            return Err(invalid("Enter an increasing range of positive bar numbers"));
        }
        let grid = self.measure_grid()?;
        let first = grid
            .get(bars.start() - 1)
            .ok_or_else(|| invalid(format!("This movement has {} bars", grid.len())))?;
        let last = grid
            .get(bars.end() - 1)
            .ok_or_else(|| invalid(format!("This movement has {} bars", grid.len())))?;
        Ok((self.range.start + first.start).checked(span())?
            ..(self.range.start + last.end).checked(span())?)
    }

    pub(crate) fn measure_grid(&self) -> Result<Vec<Measure>> {
        measures(
            self.range.end - self.range.start,
            &self.meter,
            self.pickup,
            "Navigation is limited to 10,000 bars per movement",
        )
    }
}

fn span() -> Span {
    Span::single(Position::start())
}

pub(crate) fn invalid(message: impl Into<String>) -> CarmenError {
    ErrorSource::Music(message.into()).with_span(span())
}

impl Performance {
    /// Find rendered notes authored at source spans selected by the caller.
    /// Indices follow the flattened performance track and note order. Callers can
    /// read each note's use site and transformation without guessing from its pitch.
    pub fn source_uses<'a>(
        &'a self,
        contains: impl Fn(Span) -> bool + 'a,
    ) -> impl Iterator<Item = usize> + 'a {
        self.tracks
            .iter()
            .flat_map(|track| &track.notes)
            .enumerate()
            .filter_map(move |(index, note)| {
                note.source
                    .as_deref()
                    .filter(|origin| contains(origin.authored))
                    .map(|_| index)
            })
    }

    pub fn from_score(score: &Score) -> Result<Self> {
        Ok(Self::from_score_with_movements(score)?.0)
    }

    /// Evaluate the performance and retain its exact movement and bar coordinates.
    ///
    /// # Errors
    /// Reports invalid notation timing, tempo, or meter conflicts.
    pub fn from_score_with_movements(score: &Score) -> Result<(Self, Vec<PerformanceMovement>)> {
        let mut output = Self {
            length: ZERO,
            tracks: Vec::new(),
            tempos: BTreeMap::new(),
            meters: BTreeMap::new(),
        };
        let mut movements = Vec::new();
        let mut cue_ids = BTreeSet::new();
        for (timeline, movement) in score.timelines() {
            let offset = output.length;
            let first_track = output.tracks.len();
            let duration = timeline.total_duration().checked(span())?;
            let ctx: Vec<_> = score
                .context_changes
                .iter()
                .chain(movement.into_iter().flat_map(|m| &m.context_changes))
                .chain(&timeline.context_changes)
                .cloned()
                .collect();
            let mut tempos = timeline_settings(timeline, &ctx, "tempos", |change| {
                match (&change.key, &change.value) {
                    (MetadataKey::Tempo, MetadataValue::Number(bpm)) => Some(*bpm),
                    _ => None,
                }
            })?;
            tempos.entry(ZERO).or_insert(120.0);
            let mut meters =
                timeline_settings(timeline, &ctx, "time signatures", |change| {
                    match (&change.key, &change.value) {
                        (MetadataKey::TimeSignature, MetadataValue::TimeSignature(n, d)) => {
                            Some((*n, *d))
                        }
                        _ => None,
                    }
                })?;
            meters.entry(ZERO).or_insert((4, 4));
            for (at, bpm) in tempos {
                let micros = (60_000_000.0 / bpm).round();
                if !micros.is_finite() || !(1.0..=16_777_215.0).contains(&micros) {
                    return Err(invalid(format!("Tempo outside the MIDI range: {bpm} BPM")));
                }
                output
                    .tempos
                    .insert((offset + at).checked(span())?, micros as u32);
            }
            for (&at, &meter) in &meters {
                output.meters.insert((offset + at).checked(span())?, meter);
            }

            for (index, part) in timeline.parts.iter().enumerate() {
                let mut track = PerformanceTrack {
                    name: part
                        .name
                        .clone()
                        .or_else(|| part.instrument.clone())
                        .unwrap_or_else(|| format!("Part {}", index + 1)),
                    channel: part.channel,
                    notes: Vec::new(),
                    programs: part
                        .midi_program()
                        .into_iter()
                        .map(|program| (offset, program - 1))
                        .collect(),
                    midi_events: Vec::new(),
                };
                let start = (offset + part.offset).checked(span())?;
                for change in &part.context_changes {
                    if let MetadataValue::MidiEvent(delay, event) = change.value {
                        let local = (part.offset + delay).checked(span())?;
                        if local > duration {
                            return Err(invalid("A MIDI event lies after the end of its movement"));
                        }
                        let time = (offset + local).checked(span())?;
                        if let MidiEvent::Program(program) = event {
                            track.programs.insert(time, program - 1);
                        } else {
                            track.midi_events.push((time, event));
                        }
                    }
                }
                track.midi_events.sort_by_key(|event| event.0);
                let transposition = part
                    .instrument_transposition()
                    .map_or(0, |(_, semitones)| i32::from(semitones));
                append_notes(
                    &mut track.notes,
                    &part.events,
                    start,
                    &mut Dynamic::Mp,
                    transposition,
                    Attack::default(),
                )?;
                for voice in part.staves.iter().flat_map(|staff| &staff.voices) {
                    append_notes(
                        &mut track.notes,
                        &voice.events,
                        start,
                        &mut Dynamic::Mp,
                        transposition,
                        Attack::default(),
                    )?;
                }
                track.notes.sort_by_key(|note| note.start);
                output.tracks.push(track);
            }
            output.length = (offset + duration).checked(span())?;
            let name = if let Some(movement) = movement {
                movement
                    .name
                    .clone()
                    .filter(|name| !name.is_empty())
                    .unwrap_or_else(|| format!("Movement {}", movements.len() + 1))
            } else {
                score
                    .name
                    .clone()
                    .filter(|name| !name.is_empty())
                    .unwrap_or_else(|| "Score".into())
            };
            let cue = ctx
                .iter()
                .rev()
                .find_map(|change| match (&change.key, &change.value) {
                    (MetadataKey::Cue, MetadataValue::Cue(cue)) => Some(cue.clone()),
                    _ => None,
                });
            if let Some(cue) = &cue {
                if !cue_ids.insert(cue.id.clone()) {
                    return Err(invalid(format!(
                        "Cue '{}' identifies more than one movement",
                        cue.id
                    )));
                }
            }
            movements.push(PerformanceMovement {
                name,
                range: offset..output.length,
                tracks: first_track..output.tracks.len(),
                rehearsal_marks: rehearsal_marks(timeline, &ctx)?,
                cue,
                pickup: crate::core::context::timeline_pickup(timeline, &ctx, &meters)?,
                meter: meters,
            });
        }
        if let Some(&end) = output.tempos.keys().chain(output.meters.keys()).max() {
            output.length = output.length.max(end);
        }
        Ok((output, movements))
    }
}

#[derive(Default, Clone, Copy)]
struct Attack {
    staccato: bool,
    accent: bool,
}

fn append_notes(
    notes: &mut Vec<PerformanceNote>,
    events: &[MusicalEvent],
    offset: Fraction,
    dynamic: &mut Dynamic,
    transposition: i32,
    first_attack: Attack,
) -> Result<()> {
    let mut inherited = first_attack;
    for event in events {
        let attack = Attack {
            staccato: inherited.staccato || event.attributes.contains(&Attribute::Staccato),
            accent: inherited.accent || event.attributes.contains(&Attribute::Accent),
        };
        if let Some(marking) = event.dynamic {
            *dynamic = marking;
        }
        let start = (offset + event.offset).checked(span())?;
        let end = (start + event.duration.fraction).checked(span())?;
        let mut append = |pitch: Pitch| -> Result<()> {
            let midi = pitch.sounding_semitone() + transposition;
            if !(0..=127).contains(&midi) || start >= end {
                return Err(invalid(format!(
                    "Unplayable note {} at {start}",
                    pitch.to_note_name()
                )));
            }
            let mut velocity = dynamic.to_velocity().min(127);
            if velocity > 0 {
                if attack.accent {
                    velocity = (velocity + 12).min(127);
                }
                // Keep the full gate if an unusually fine written grid cannot represent its midpoint.
                let sounding_end = if attack.staccato {
                    (start + event.duration.fraction * Fraction::new(1, 2))
                        .checked(span())
                        .unwrap_or(end)
                } else {
                    end
                };
                notes.push(PerformanceNote {
                    start,
                    end,
                    sounding_end,
                    pitch,
                    midi: midi as u8,
                    velocity,
                    source: event.source.clone(),
                });
            }
            Ok(())
        };
        match &event.content {
            EventContent::Note(pitch) => append(*pitch)?,
            EventContent::Chord(chord) => {
                for pitch in &chord.pitches {
                    append(*pitch)?;
                }
            }
            EventContent::Sequence(inner) => {
                append_notes(notes, inner, start, dynamic, transposition, attack)?
            }
            EventContent::Rest => {}
        }
        inherited = Attack::default();
    }
    Ok(())
}

/// Prepare an evaluated musical expression for audition.
pub fn audition_score(value: &Value) -> Option<Score> {
    if let Value::Score(score) = value {
        return Some(score.clone());
    }
    let timeline = match value {
        Value::Timeline(timeline) => timeline.clone(),
        Value::Part(part) => Timeline::default().with_part(part.clone()),
        Value::Staff(staff) => {
            Timeline::default().with_part(Part::default().with_staff(staff.clone()))
        }
        value => {
            let mut events = Vec::new();
            collect_audition_events(value, &mut events)?;
            if events.is_empty() {
                return None;
            }
            let mut part = Part::new(Some("Selection".into()));
            let mut offset = ZERO;
            for event in events {
                let end = offset + event.total_duration();
                part.add_event(event.with_offset(offset));
                offset = end;
            }
            Timeline::default().with_part(part)
        }
    };
    Some(Score::default().with_timeline(timeline))
}

fn collect_audition_events(value: &Value, events: &mut Vec<MusicalEvent>) -> Option<()> {
    if let Value::List(items) = value {
        items
            .iter()
            .try_for_each(|item| collect_audition_events(item, events))?;
    } else {
        events.push(note_or_event(value)?);
    }
    Some(())
}

fn note_or_event(value: &Value) -> Option<MusicalEvent> {
    match value {
        Value::Pitch(pitch) => Some(MusicalEvent::note(*pitch, Duration::quarter())),
        Value::Chord(Chord { pitches }) => Some(MusicalEvent::chord(
            Chord {
                pitches: pitches.clone(),
            },
            Duration::quarter(),
        )),
        Value::MusicalEvent(event) => Some(event.clone()),
        Value::Rest => Some(MusicalEvent::rest(Duration::quarter())),
        _ => None,
    }
}
