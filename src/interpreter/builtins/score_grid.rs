use super::{
    grid, mark_transformed, sequence::integer, BuiltinFunction, BuiltinRegistry, Implementation,
};
use crate::common::fraction::Fraction;
use crate::core::{EventContent, MetadataValue, MusicalEvent, Part, Pitch, Score};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Result, Span};
use crate::interpreter::{Interpreter, Value};
use crate::performance::{Performance, PerformanceMovement};
use std::collections::BTreeSet;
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
    registry.register(
        Box::new(ScoreGrid::Passage),
        "score, voices, first_bar, last_bar, movement_number=1",
        "Read bar, beat, pitches and attack, hold, release or rest for independently timed voices.",
    );
    registry.insert(
    "transform_passage",
    "score, voice, first_bar, last_bar, transform, movement_number=1",
    "Apply a phrase function to one written voice in inclusive bars, preserving the span and other voices.",
    Implementation::Contextual(transform_passage),
);
    registry.insert(
        "solve_passage",
        "score, voices, first_bar, last_bar, domains, rules, movement_number=1, prefer=[], alternative=1, across=[], prefer_across=[]",
        "Find new pitches in a written polyphonic passage while preserving rhythms and held notes.",
        Implementation::Contextual(solve_passage),
    );
}

enum ScoreGrid {
    Read,
    Replace,
    Passage,
}

impl BuiltinFunction for ScoreGrid {
    fn name(&self) -> &'static str {
        match self {
            Self::Read => "score_pitch_grid",
            Self::Replace => "with_score_pitch_grid",
            Self::Passage => "score_passage",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let (args, replacement) = match (self, args) {
            (Self::Read | Self::Passage, args) => (args, None),
            (Self::Replace, [selection @ .., Value::List(rows)]) => (selection, Some(rows)),
            _ => return Err(invalid("Supply a grid of replacement pitches")),
        };
        let movement = movement_number(kwargs, *span)?;
        let passage = matches!(self, Self::Passage);
        let selection = Selection::new(args, movement, passage, *span)?;
        if passage {
            return Ok(selection.read(&selection.moments(*span)?));
        }
        let Selection { score, lanes, .. } = selection;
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

fn invalid(message: impl Into<String>, span: Span) -> CarmenError {
    ErrorSource::Argument(message.into()).with_span(span)
}

fn movement_number(kwargs: &[(String, Value)], span: Span) -> Result<usize> {
    match kwargs {
        [] => Ok(1),
        [(name, Value::Number(number))] if name == "movement_number" => {
            positive(*number, "Movement", span)
        }
        _ => Err(invalid("Use one optional movement_number", span)),
    }
}

struct Selection<'a> {
    score: &'a Score,
    lanes: Vec<(Lane, Vec<Slot>)>,
    window: Range<Fraction>,
    clock: PerformanceMovement,
}

impl<'a> Selection<'a> {
    fn new(args: &'a [Value], movement: usize, overlap: bool, span: Span) -> Result<Self> {
        let [Value::Score(score), Value::List(voices), Value::Number(first), Value::Number(last)] =
            args
        else {
            return Err(invalid(
                "Supply a score, a list of voices and first and last bar numbers",
                span,
            ));
        };
        let first = positive(*first, "First bar", span)?;
        let last = positive(*last, "Last bar", span)?;
        if !(1..=16).contains(&voices.len()) {
            return Err(invalid("Select 1 to 16 distinct voices", span));
        }
        let selected = score
            .movement_score(movement)
            .ok_or_else(|| invalid("The selected movement is absent from the score", span))?;
        let (_, movements) = Performance::from_score_with_movements(&selected)?;
        let clock = movements
            .into_iter()
            .next()
            .ok_or_else(|| invalid("The movement is empty", span))?;
        let window = clock
            .bar_range(first..=last)
            .map_err(|error| error.source.with_span(span))?;
        let timeline = selected.timelines().next().expect("validated movement").0;
        let mut lanes = Vec::new();
        for voice in voices {
            let lane = Lane::select(&timeline.parts, voice, span)?;
            if lanes.iter().any(|(other, _)| *other == lane) {
                return Err(invalid("Select each voice only once", span));
            }
            let part = &timeline.parts[lane.part];
            let mut slots = Vec::new();
            collect(
                lane.events(part),
                part.offset,
                &window,
                overlap,
                &mut Vec::new(),
                &mut slots,
                span,
            )?;
            slots.sort_unstable_by_key(|slot| slot.start);
            if slots.windows(2).any(|pair| pair[0].end > pair[1].start) {
                return Err(invalid("A selected voice has overlapping notes", span));
            }
            lanes.push((lane, slots));
        }
        Ok(Self {
            score,
            lanes,
            window,
            clock,
        })
    }

    fn moments(&self, span: Span) -> Result<Vec<Moment>> {
        let grid = self.clock.measure_grid()?;
        let mut times = BTreeSet::from([self.window.start]);
        times.extend(
            grid.iter()
                .map(|bar| bar.start)
                .filter(|at| self.window.contains(at)),
        );
        for (_, slots) in &self.lanes {
            for slot in slots {
                times.extend(
                    [slot.start, slot.end]
                        .into_iter()
                        .filter(|at| self.window.contains(at)),
                );
            }
        }
        if times.len() > 256 {
            return Err(invalid(
                "The passage has more than 256 time points. Select fewer bars",
                span,
            ));
        }
        times
            .into_iter()
            .map(|at| {
                let bar = grid.partition_point(|bar| bar.start <= at);
                let start = grid[bar - 1].start;
                let denominator = self
                    .clock
                    .meter
                    .range(..=start)
                    .next_back()
                    .map_or(4, |(_, &(_, unit))| unit);
                let beat = (Fraction::new(1, 1) + (at - start) * Fraction::new(denominator, 1))
                    .checked(span)?;
                let cells = self
                    .lanes
                    .iter()
                    .map(|(_, slots)| {
                        let Some(index) = slots
                            .partition_point(|slot| slot.start <= at)
                            .checked_sub(1)
                        else {
                            return Cell::Rest;
                        };
                        let slot = &slots[index];
                        if slot.start == at {
                            Cell::Attack(index)
                        } else if at < slot.end {
                            Cell::Hold(index)
                        } else if at == slot.end {
                            Cell::Release
                        } else {
                            Cell::Rest
                        }
                    })
                    .collect();
                Ok(Moment { bar, beat, cells })
            })
            .collect()
    }

    fn read(&self, moments: &[Moment]) -> Value {
        Value::List(
            moments
                .iter()
                .map(|moment| {
                    Value::List(vec![
                        Value::Number(moment.bar as f64),
                        Value::Number(moment.beat.to_f64()),
                        Value::List(
                            moment
                                .cells
                                .iter()
                                .zip(&self.lanes)
                                .map(|(cell, (_, slots))| {
                                    cell.slot().map_or(Value::Rest, |index| {
                                        Value::Pitch(slots[index].pitch)
                                    })
                                })
                                .collect(),
                        ),
                        Value::List(
                            moment
                                .cells
                                .iter()
                                .map(|cell| Value::String(cell.name().into()))
                                .collect(),
                        ),
                    ])
                })
                .collect(),
        )
    }
}

struct Moment {
    bar: usize,
    beat: Fraction,
    cells: Vec<Cell>,
}

impl Moment {
    fn location(&self) -> String {
        let beat = if self.beat.denominator == 1 {
            self.beat.numerator.to_string()
        } else {
            self.beat.to_string()
        };
        format!("Bar {}, beat {beat}", self.bar)
    }
}

enum Cell {
    Attack(usize),
    Hold(usize),
    Release,
    Rest,
}

impl Cell {
    fn slot(&self) -> Option<usize> {
        match self {
            Self::Attack(index) | Self::Hold(index) => Some(*index),
            Self::Release | Self::Rest => None,
        }
    }

    fn name(&self) -> &'static str {
        match self {
            Self::Attack(_) => "attack",
            Self::Hold(_) => "hold",
            Self::Release => "release",
            Self::Rest => "rest",
        }
    }
}

enum Domain<'a> {
    Written,
    Fixed(Pitch),
    Choices(&'a [Value]),
    Range(Pitch, Pitch),
    Function(&'a Value),
}

impl<'a> Domain<'a> {
    fn new(value: &'a Value, span: Span) -> Result<Self> {
        match value {
            Value::Rest => Ok(Self::Written),
            Value::Pitch(pitch) => Ok(Self::Fixed(*pitch)),
            Value::List(choices) if pitch_choices(choices) => Ok(Self::Choices(choices)),
            Value::Chord(chord) => match chord.pitches.as_slice() {
                [low, high] if low.cents() == 0 && high.cents() == 0 &&
                    (0..=127).contains(&low.sounding_semitone()) &&
                    (low.sounding_semitone()..=127).contains(&high.sounding_semitone()) =>
                    Ok(Self::Range(*low, *high)),
                _ => Err(invalid("Use an increasing chromatic pitch range (low, high) within MIDI 0–127", span)),
            },
            Value::Function { params, .. } if params.len() == 3 => Ok(Self::Function(value)),
            _ => Err(invalid(
                "Give each voice ~, a pitch, a pitch list, a range (low, high), or a function taking (bar, beat, written)",
                span,
            )),
        }
    }

    fn choices(
        &self,
        engine: &mut Interpreter,
        moment: &Moment,
        written: Pitch,
        span: Span,
    ) -> Result<Value> {
        match self {
            Self::Written => Ok(Value::Pitch(written)),
            Self::Fixed(pitch) => Ok(Value::Pitch(*pitch)),
            Self::Choices(choices) => Ok(Value::List(choices.to_vec())),
            Self::Range(low, high) => Ok(Value::List(
                (low.to_midi()..=high.to_midi())
                    .map(|midi| {
                        let pitch = Pitch::from_midi(midi);
                        Value::Pitch(if pitch == written {
                            written
                        } else if pitch == *low {
                            *low
                        } else if pitch == *high {
                            *high
                        } else {
                            pitch
                        })
                    })
                    .collect(),
            )),
            Self::Function(function) => {
                let result = grid::call(
                    engine,
                    function,
                    &[
                        Value::Number(moment.bar as f64),
                        Value::Number(moment.beat.to_f64()),
                        Value::Pitch(written),
                    ],
                    span,
                )?;
                match &result {
                    Value::Pitch(_) => Ok(result),
                    Value::List(choices) if pitch_choices(choices) => Ok(result),
                    _ => Err(invalid(format!("{}: the pitch domain function must return a pitch or a nonempty pitch list", moment.location()), span)),
                }
            }
        }
    }
}

fn pitch_choices(choices: &[Value]) -> bool {
    (1..=256).contains(&choices.len())
        && choices
            .iter()
            .all(|choice| matches!(choice, Value::Pitch(_)))
}

fn solve_passage(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let [selection @ .., Value::List(domains), rules @ Value::List(_)] = args else {
        return Err(invalid(
            "Supply a score passage, voice domains and a list of rules",
            span,
        ));
    };
    let (movement_options, options): (Vec<_>, Vec<_>) = kwargs
        .iter()
        .cloned()
        .partition(|(key, _)| key == "movement_number");
    let movement = movement_number(&movement_options, span)?;
    let selection = Selection::new(selection, movement, true, span)?;
    if domains.len() != selection.lanes.len() {
        return Err(invalid("Supply one pitch domain per selected voice", span));
    }
    let domains = domains
        .iter()
        .map(|value| Domain::new(value, span))
        .collect::<Result<Vec<_>>>()?;
    let moments = selection.moments(span)?;
    let mut pitches: Vec<Vec<_>> = selection
        .lanes
        .iter()
        .map(|(_, slots)| slots.iter().map(|slot| Value::Pitch(slot.pitch)).collect())
        .collect();
    let mut rows = Vec::new();
    let mut steps = Vec::new();
    for (index, moment) in moments.iter().enumerate() {
        let mut row = Vec::new();
        let mut held = Vec::new();
        for (lane, cell) in moment.cells.iter().enumerate() {
            if let Cell::Attack(note) = cell {
                let slot = &selection.lanes[lane].1[*note];
                if slot.end <= selection.window.end {
                    pitches[lane][*note] =
                        domains[lane].choices(engine, moment, slot.pitch, span)?;
                }
            }
            if index > 0 && matches!(cell, Cell::Hold(_)) {
                held.push(lane);
            }
            row.push(
                cell.slot()
                    .map_or(Value::Rest, |note| pitches[lane][note].clone()),
            );
        }
        steps.push(grid::PassageStep {
            location: moment.location(),
            held,
            rhythmic: false,
        });
        rows.push(Value::List(row));
    }
    let Value::List(solution) = grid::solve_steps(
        engine,
        &[Value::List(rows), rules.clone()],
        &options,
        Some(&steps),
        span,
    )?
    else {
        unreachable!("grid solver returns a row for every moment");
    };
    let mut score = selection.score.clone();
    let parts = movement_parts(&mut score, movement);
    for (moment, row) in moments.iter().zip(solution) {
        let Value::List(row) = row else {
            unreachable!("grid solver returns lists of pitches and rests");
        };
        for ((cell, pitch), (lane, slots)) in moment.cells.iter().zip(row).zip(&selection.lanes) {
            if let (Cell::Attack(note), Value::Pitch(pitch)) = (cell, pitch) {
                set_pitch(parts, lane, &slots[*note], pitch, span)?;
            }
        }
    }
    Ok(Value::Score(score))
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

    fn events_mut<'a>(&self, part: &'a mut Part) -> &'a mut Vec<MusicalEvent> {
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
    overlap: bool,
    path: &mut Vec<usize>,
    slots: &mut Vec<Slot>,
    span: Span,
) -> Result<()> {
    for (index, event) in events.iter().enumerate() {
        let start = (base + event.offset).checked(span)?;
        path.push(index);
        let end = (start + event.duration.fraction).checked(span)?;
        let included =
            window.contains(&start) || (overlap && start < window.start && end > window.start);
        match &event.content {
            EventContent::Sequence(children) => {
                collect(children, start, window, overlap, path, slots, span)?
            }
            EventContent::Note(pitch) if included => {
                if !overlap && end > window.end {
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
            EventContent::Chord(_) if included => {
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
    let parts = movement_parts(&mut result, movement);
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
            set_pitch(parts, lane, &slots[row], *new, span)?;
        }
    }
    Ok(Value::Score(result))
}

fn movement_parts(score: &mut Score, movement: usize) -> &mut [Part] {
    &mut score
        .timeline
        .iter_mut()
        .chain(
            score
                .movements
                .iter_mut()
                .map(|movement| &mut movement.timeline),
        )
        .nth(movement - 1)
        .expect("validated movement")
        .parts
}

fn set_pitch(parts: &mut [Part], lane: &Lane, slot: &Slot, pitch: Pitch, span: Span) -> Result<()> {
    if pitch.written() != slot.pitch.written() || pitch.cents() != slot.pitch.cents() {
        let event = event_at(lane.events_mut(&mut parts[lane.part]), &slot.path)
            .ok_or_else(|| invalid("The written note could not be replaced", span))?;
        event.content = EventContent::Note(pitch);
        mark_transformed(&mut event.source, span);
    }
    Ok(())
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

fn transform_passage(
    engine: &mut Interpreter,
    args: &[Value],
    kwargs: &[(String, Value)],
    span: Span,
) -> Result<Value> {
    let [Value::Score(score), voice, Value::Number(first), Value::Number(last), transform] = args
    else {
        return Err(invalid(
            "Supply a score, voice, first and last bar, and one phrase function",
            span,
        ));
    };
    let movement = movement_number(kwargs, span)?;
    revise_passage(score, voice, *first, *last, movement, span, |phrase, _| {
        grid::call(engine, transform, &[Value::List(phrase)], span)
    })
    .map(Value::Score)
}

pub(super) fn revise_passage(
    score: &Score,
    voice: &Value,
    first: f64,
    last: f64,
    movement: usize,
    span: Span,
    transform: impl FnOnce(Vec<Value>, Fraction) -> Result<Value>,
) -> Result<Score> {
    let first = positive(first, "First bar", span)?;
    let last = positive(last, "Last bar", span)?;
    let selected = score
        .movement_score(movement)
        .ok_or_else(|| invalid("The selected movement is absent", span))?;
    let (_, clock) = Performance::from_score_with_movements(&selected)?;
    let window = clock
        .first()
        .ok_or_else(|| invalid("The selected movement has no clock", span))?
        .bar_range(first..=last)
        .map_err(|error| error.source.with_span(span))?;
    let parts = &selected
        .timelines()
        .next()
        .expect("selected movement")
        .0
        .parts;
    let lane = Lane::select(parts, voice, span)?;
    let part = &parts[lane.part];
    if window.start < part.offset {
        return Err(invalid(
            "Choose bars after the selected player's offset",
            span,
        ));
    }
    let start = (window.start - part.offset).checked(span)?;
    let end = (window.end - part.offset).checked(span)?;
    let mut events = Vec::new();
    let zero = Fraction::new(0, 1);
    flatten_phrase(lane.events(part), zero, &mut events, span)?;
    events.sort_by_key(|event| event.offset);
    let mut prefix = Vec::new();
    let mut suffix = Vec::new();
    let mut phrase = Vec::new();
    let mut cursor = start;
    let gap = |from, to| -> Result<MusicalEvent> {
        let fraction: Fraction = to - from;
        Ok(MusicalEvent::rest(crate::core::Duration {
            fraction: fraction.checked(span)?,
        }))
    };
    for mut event in events {
        let event_end = (event.offset + event.duration.fraction).checked(span)?;
        if event_end <= start {
            prefix.push(event);
        } else if event.offset >= end {
            suffix.push(event);
        } else {
            if event.offset < cursor || event_end > end {
                return Err(invalid("A voiced event overlaps another event or crosses a selection edge. Choose different bars", span));
            }
            if cursor < event.offset {
                phrase.push(Value::MusicalEvent(gap(cursor, event.offset)?));
            }
            cursor = event_end;
            event.offset = zero;
            phrase.push(Value::MusicalEvent(event));
        }
    }
    if cursor < end {
        phrase.push(Value::MusicalEvent(gap(cursor, end)?));
    }
    let style = |events: &[MusicalEvent]| {
        let dynamic = events.iter().rev().find_map(|event| event.dynamic);
        let technique = events.iter().rev().find_map(|event| {
            event
                .attributes
                .iter()
                .rev()
                .find(|attr| {
                    matches!(
                        attr,
                        crate::core::Attribute::Arco | crate::core::Attribute::Pizzicato
                    )
                })
                .cloned()
        });
        (dynamic, technique)
    };
    let inherited = style(&prefix);
    let outgoing_dynamic = phrase
        .iter()
        .rev()
        .find_map(|value| match value {
            Value::MusicalEvent(event) => event.dynamic,
            _ => None,
        })
        .or(inherited.0);
    let outgoing_technique = phrase
        .iter()
        .rev()
        .find_map(|value| match value {
            Value::MusicalEvent(event) => event
                .attributes
                .iter()
                .rev()
                .find(|attr| {
                    matches!(
                        attr,
                        crate::core::Attribute::Arco | crate::core::Attribute::Pizzicato
                    )
                })
                .cloned(),
            _ => None,
        })
        .or_else(|| inherited.1.clone());
    let mut transformed = transform(phrase, (end - start).checked(span)?)?;
    let mut gestures = Vec::new();
    while let Value::Scoped { changes, value } = transformed {
        for mut change in changes {
            match &mut change.value {
                MetadataValue::TargetHairpin(target) => {
                    if let Some((staff, voice)) = lane.staff_voice {
                        if part.staves[staff].voices.len() > 1 {
                            target.voice = Some(voice);
                        }
                    }
                    target.occurrence = Some(span);
                }
                MetadataValue::Automation(gesture) => {
                    if lane.staff_voice.is_some_and(|(staff, _)| part.staves[staff].voices.len() > 1) {
                        return Err(invalid(
                            "A timbre gesture would affect another voice. Select a separate part.",
                            gesture.source,
                        ));
                    }
                    gesture.occurrence = Some(span);
                }
                _ => {
                    return Err(invalid(
                        "The transformation must return timed notes, chords or rests. Use crescendo or diminuendo for a target hairpin.",
                        span,
                    ))
                }
            }
            gestures.push(super::super::shift_context_change(change, start, span)?);
        }
        transformed = *value;
    }
    let carries = gestures
        .iter()
        .any(|change| matches!(change.value, MetadataValue::TargetHairpin(_)));
    let mut replacement = Vec::new();
    let mut cursor = start;
    append_transformed(transformed, &mut cursor, &mut replacement, span)?;
    if cursor != end {
        return Err(invalid(
            "The transformation must keep the selected bars' total duration",
            span,
        ));
    }
    if let Some(next) = suffix.first_mut() {
        use crate::core::{Attribute, Dynamic};
        let after = style(&replacement);
        if !carries && next.dynamic.is_none() && after.0.or(inherited.0) != outgoing_dynamic {
            next.dynamic = Some(outgoing_dynamic.unwrap_or(Dynamic::Mp));
        }
        if !next
            .attributes
            .iter()
            .any(|attr| matches!(attr, Attribute::Arco | Attribute::Pizzicato))
            && after.1.or(inherited.1) != outgoing_technique
        {
            next.attributes
                .push(outgoing_technique.unwrap_or(Attribute::Arco));
        }
    }
    prefix.extend(replacement);
    prefix.extend(suffix);
    let mut result = score.clone();
    let part = &mut movement_parts(&mut result, movement)[lane.part];
    *lane.events_mut(part) = prefix;
    match lane.staff_voice {
        Some((staff, _)) => part.staves[staff].context_changes.extend(gestures),
        None => part.context_changes.extend(gestures),
    }
    super::super::prepare_part(part, span)?;
    Ok(result)
}

pub(super) fn flatten_phrase(
    events: &[MusicalEvent],
    base: Fraction,
    result: &mut Vec<MusicalEvent>,
    span: Span,
) -> Result<()> {
    for event in events {
        let at = (base + event.offset).checked(span)?;
        if let EventContent::Sequence(inner) = &event.content {
            let first = result.len();
            flatten_phrase(inner, at, result, span)?;
            if let Some(head) = result.get_mut(first) {
                head.dynamic = head.dynamic.or(event.dynamic);
                for attribute in &event.attributes {
                    if !head.attributes.contains(attribute) {
                        head.attributes.push(attribute.clone());
                    }
                }
            }
        } else {
            result.push(event.clone().with_offset(at));
        }
    }
    Ok(())
}

pub(super) fn append_transformed(
    value: Value,
    cursor: &mut Fraction,
    result: &mut Vec<MusicalEvent>,
    span: Span,
) -> Result<()> {
    match value {
        Value::List(values) => {
            for value in values {
                append_transformed(value, cursor, result, span)?;
            }
        }
        Value::MusicalEvent(event) => {
            let start = result.len();
            let event = event.with_offset(*cursor);
            *cursor = (*cursor + event.total_duration()).checked(span)?;
            flatten_phrase(&[event], Fraction::new(0, 1), result, span)?;
            if result[start..]
                .iter()
                .any(|event| event.duration.fraction.numerator == 0)
            {
                return Err(invalid(
                    "The transformed phrase has an event with no duration",
                    span,
                ));
            }
        }
        _ => {
            return Err(invalid(
                "The transformation must return timed notes, chords or rests",
                span,
            ))
        }
    }
    Ok(())
}
