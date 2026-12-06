use super::{mark_transformed, sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{EventContent, MusicalEvent, Part, Pitch, Score};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use crate::performance::Performance;
use std::ops::Range;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(
        Box::new(ScoreGrid::Read),
        "score, voices, first_bar, last_bar, movement_number=1",
        "Read the shared written pitch attacks of selected voices as a constraint grid.",
    );
    registry.register(
        Box::new(ScoreGrid::Replace),
        "score, voices, first_bar, last_bar, pitches, movement_number=1",
        "Replace the selected written pitches while preserving the rest of the score.",
    );
}

enum ScoreGrid {
    Read,
    Replace,
}

impl BuiltinFunction for ScoreGrid {
    fn name(&self) -> &'static str {
        match self {
            Self::Read => "score_pitch_grid",
            Self::Replace => "with_score_pitch_grid",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let (args, replacement) = match (self, args) {
            (Self::Read, args) => (args, None),
            (Self::Replace, [selection @ .., Value::List(rows)]) => (selection, Some(rows)),
            _ => return Err(invalid("Supply a grid of replacement pitches")),
        };
        let [Value::Score(score), Value::List(voices), Value::Number(first), Value::Number(last)] =
            args
        else {
            return Err(invalid(
                "Supply a score, a list of voices and first and last bar numbers",
            ));
        };
        let movement = match kwargs {
            [] => 1,
            [(name, Value::Number(number))] if name == "movement_number" => {
                positive(*number, "Movement", *span)?
            }
            _ => return Err(invalid("Use one optional movement number")),
        };
        let first = positive(*first, "First bar", *span)?;
        let last = positive(*last, "Last bar", *span)?;
        if !(1..=16).contains(&voices.len()) {
            return Err(invalid("Select 1 to 16 distinct voices"));
        }
        let selected = score
            .movement_score(movement)
            .ok_or_else(|| invalid("The selected movement is absent from the score"))?;
        let (_, movements) = Performance::from_score_with_movements(&selected)?;
        let window = movements
            .first()
            .ok_or_else(|| invalid("The movement is empty"))?
            .bar_range(first..=last)
            .map_err(|error| error.source.with_span(*span))?;
        let timeline = selected
            .timelines()
            .next()
            .expect("selected movement exists")
            .0;
        let mut lanes = Vec::new();
        for voice in voices {
            let lane = Lane::select(&timeline.parts, voice, *span)?;
            if lanes.iter().any(|(other, _)| *other == lane) {
                return Err(invalid("Select each voice only once"));
            }
            let part = &timeline.parts[lane.part];
            let mut slots = Vec::new();
            collect(
                lane.events(part),
                part.offset,
                &window,
                &mut Vec::new(),
                &mut slots,
                *span,
            )?;
            slots.sort_unstable_by_key(|slot| slot.start);
            if slots.windows(2).any(|pair| pair[0].end > pair[1].start) {
                return Err(invalid("A selected voice has overlapping notes"));
            }
            lanes.push((lane, slots));
        }
        let first_lane = &lanes[0].1;
        if !(1..=256).contains(&first_lane.len()) {
            return Err(invalid(
                "Select a passage with 1 to 256 pitched attacks per voice",
            ));
        }
        for (_, slots) in &lanes[1..] {
            if !slots
                .iter()
                .map(|slot| slot.start)
                .eq(first_lane.iter().map(|slot| slot.start))
            {
                return Err(invalid(
                    "The selected voices must share the same written attack positions",
                ));
            }
        }
        if let Some(rows) = replacement {
            replace(score, movement, &lanes, rows, *span)
        } else {
            Ok(Value::List(
                (0..first_lane.len())
                    .map(|row| {
                        Value::List(
                            lanes
                                .iter()
                                .map(|(_, slots)| Value::Pitch(slots[row].pitch))
                                .collect(),
                        )
                    })
                    .collect(),
            ))
        }
    }
}

fn positive(value: f64, label: &str, span: Span) -> Result<usize> {
    let number = integer(value, label, span)?;
    if number < 1 {
        return Err(ErrorSource::Argument(format!("{label} must be at least 1")).with_span(span));
    }
    Ok(number as usize)
}

#[derive(PartialEq)]
struct Lane {
    part: usize,
    staff_voice: Option<(usize, usize)>,
}

impl Lane {
    fn select(parts: &[Part], value: &Value, span: Span) -> Result<Self> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(span);
        let (name, staff_voice) = match value {
            Value::String(name) => (name, None),
            Value::List(address) => match address.as_slice() {
                [Value::String(name), Value::Number(staff), Value::Number(voice)] => {
                    let staff = integer(*staff, "Staff number", span)?;
                    if staff < 0 {
                        return Err(invalid("A staff number must be nonnegative"));
                    }
                    (
                        name,
                        Some((staff as u32, positive(*voice, "Voice", span)? - 1)),
                    )
                }
                _ => {
                    return Err(invalid(
                        "Address a voice as [player, staff number, voice number]",
                    ))
                }
            },
            _ => return Err(invalid("Use a player name or an explicit voice address")),
        };
        let mut players = parts.iter().enumerate().filter(|(_, part)| {
            part.name.as_deref() == Some(name.as_str()) || part.player_id() == Some(name.as_str())
        });
        let (index, part) = players.next().ok_or_else(|| {
            invalid(&format!(
                "Player '{name}' is absent from the selected movement"
            ))
        })?;
        if players.next().is_some() {
            return Err(invalid(&format!(
                "Player '{name}' is ambiguous. Use unique player IDs."
            )));
        }
        let staff_voice = match staff_voice {
            Some((number, voice)) => {
                let staff = part
                    .staves
                    .iter()
                    .position(|staff| staff.number == number)
                    .filter(|&index| part.staves[index].voices.get(voice).is_some())
                    .ok_or_else(|| invalid(&format!("Player '{name}' has no such staff voice")))?;
                Some((staff, voice))
            }
            None => match part.staves.as_slice() {
                [] => None,
                [staff] if part.events.is_empty() && staff.voices.len() == 1 => Some((0, 0)),
                _ => {
                    return Err(invalid(&format!(
                        "Choose an explicit staff and voice for '{name}'"
                    )))
                }
            },
        };
        Ok(Self {
            part: index,
            staff_voice,
        })
    }

    fn events<'a>(&self, part: &'a Part) -> &'a [MusicalEvent] {
        match self.staff_voice {
            None => &part.events,
            Some((staff, voice)) => &part.staves[staff].voices[voice].events,
        }
    }

    fn events_mut<'a>(&self, part: &'a mut Part) -> &'a mut [MusicalEvent] {
        match self.staff_voice {
            None => &mut part.events,
            Some((staff, voice)) => &mut part.staves[staff].voices[voice].events,
        }
    }
}

struct Slot {
    start: Fraction,
    end: Fraction,
    pitch: Pitch,
    path: Vec<usize>,
}

fn collect(
    events: &[MusicalEvent],
    base: Fraction,
    window: &Range<Fraction>,
    path: &mut Vec<usize>,
    slots: &mut Vec<Slot>,
    span: Span,
) -> Result<()> {
    for (index, event) in events.iter().enumerate() {
        let start = (base + event.offset).checked(span)?;
        path.push(index);
        match &event.content {
            EventContent::Sequence(children) => {
                collect(children, start, window, path, slots, span)?
            }
            EventContent::Note(pitch) if window.contains(&start) => {
                let end = (start + event.duration.fraction).checked(span)?;
                if end > window.end {
                    return Err(ErrorSource::Argument(
                        "The selected passage ends inside a note".into(),
                    )
                    .with_span(span));
                }
                slots.push(Slot {
                    start,
                    end,
                    pitch: *pitch,
                    path: path.clone(),
                });
            }
            EventContent::Chord(_) if window.contains(&start) => {
                return Err(ErrorSource::Argument(
                    "Select single-note voices to make a pitch grid".into(),
                )
                .with_span(span));
            }
            _ => {}
        }
        path.pop();
    }
    Ok(())
}

fn replace(
    score: &Score,
    movement: usize,
    lanes: &[(Lane, Vec<Slot>)],
    rows: &[Value],
    span: Span,
) -> Result<Value> {
    let invalid = || {
        ErrorSource::Argument(
            "Supply one written pitch per selected voice at each grid step".into(),
        )
        .with_span(span)
    };
    if rows.len() != lanes[0].1.len() {
        return Err(invalid());
    }
    let mut result = score.clone();
    let timeline = result
        .timeline
        .iter_mut()
        .chain(
            result
                .movements
                .iter_mut()
                .map(|movement| &mut movement.timeline),
        )
        .nth(movement - 1)
        .expect("validated movement");
    for (row, value) in rows.iter().enumerate() {
        let Value::List(pitches) = value else {
            return Err(invalid());
        };
        if pitches.len() != lanes.len() {
            return Err(invalid());
        }
        for ((lane, slots), new) in lanes.iter().zip(pitches) {
            let Value::Pitch(new) = new else {
                return Err(invalid());
            };
            let slot = &slots[row];
            if new.written() != slot.pitch.written() || new.cents() != slot.pitch.cents() {
                let event = event_at(lane.events_mut(&mut timeline.parts[lane.part]), &slot.path)
                    .ok_or_else(|| {
                    ErrorSource::Argument("The written note could not be replaced".into())
                        .with_span(span)
                })?;
                event.content = EventContent::Note(*new);
                mark_transformed(&mut event.source, span);
            }
        }
    }
    Ok(Value::Score(result))
}

fn event_at<'a>(events: &'a mut [MusicalEvent], path: &[usize]) -> Option<&'a mut MusicalEvent> {
    let (index, remaining) = path.split_first()?;
    let event = events.get_mut(*index)?;
    if remaining.is_empty() {
        return Some(event);
    }
    let EventContent::Sequence(children) = &mut event.content else {
        return None;
    };
    event_at(children, remaining)
}
