//! The timed notes and shared clock used for audition and MIDI export.

use crate::common::fraction::Fraction;
use crate::core::{
    context::timeline_settings, Chord, Duration, Dynamic, EventContent, MetadataKey, MetadataValue,
    MusicalEvent, NoteSource, Part, Pitch, Score, Timeline,
};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Position, Result, Span};
use crate::interpreter::Value;
use std::collections::BTreeMap;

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

pub struct PerformanceTrack {
    pub name: String,
    pub channel: Option<u8>,
    pub notes: Vec<PerformanceNote>,
}

pub struct PerformanceNote {
    pub start: Fraction,
    pub end: Fraction,
    pub pitch: Pitch,
    pub midi: u8,
    pub velocity: u8,
    pub source: Option<Box<NoteSource>>,
}

fn span() -> Span {
    Span::single(Position::start())
}

pub(crate) fn invalid(message: impl Into<String>) -> CarmenError {
    ErrorSource::Music(message.into()).with_span(span())
}

impl Performance {
    pub fn from_score(score: &Score) -> Result<Self> {
        let mut output = Self {
            length: ZERO,
            tracks: Vec::new(),
            tempos: BTreeMap::new(),
            meters: BTreeMap::new(),
        };
        for (timeline, movement) in score.timelines() {
            let offset = output.length;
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
            for (at, meter) in meters {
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
                };
                let start = (offset + part.offset).checked(span())?;
                append_notes(&mut track.notes, &part.events, start, &mut Dynamic::Mp)?;
                for voice in part.staves.iter().flat_map(|staff| &staff.voices) {
                    append_notes(&mut track.notes, &voice.events, start, &mut Dynamic::Mp)?;
                }
                track.notes.sort_by_key(|note| note.start);
                output.tracks.push(track);
            }
            output.length = (offset + duration).checked(span())?;
        }
        if let Some(&end) = output.tempos.keys().chain(output.meters.keys()).max() {
            output.length = output.length.max(end);
        }
        Ok(output)
    }
}

fn append_notes(
    notes: &mut Vec<PerformanceNote>,
    events: &[MusicalEvent],
    offset: Fraction,
    dynamic: &mut Dynamic,
) -> Result<()> {
    for event in events {
        if let Some(marking) = event.dynamic {
            *dynamic = marking;
        }
        let start = (offset + event.offset).checked(span())?;
        let end = (start + event.duration.fraction).checked(span())?;
        let mut append = |pitch: Pitch| -> Result<()> {
            let midi = pitch.sounding_semitone();
            if !(0..=127).contains(&midi) || start >= end {
                return Err(invalid(format!(
                    "Unplayable note {} at {start}",
                    pitch.to_note_name()
                )));
            }
            let velocity = dynamic.to_velocity().min(127);
            if velocity > 0 {
                notes.push(PerformanceNote {
                    start,
                    end,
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
            EventContent::Sequence(inner) => append_notes(notes, inner, start, dynamic)?,
            EventContent::Rest => {}
        }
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
            let events = match value {
                Value::List(values) if !values.is_empty() => values
                    .iter()
                    .map(note_or_event)
                    .collect::<Option<Vec<_>>>()?,
                value => vec![note_or_event(value)?],
            };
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
