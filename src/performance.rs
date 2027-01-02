//! The timed notes and shared clock used for audition and MIDI export.

use crate::common::fraction::Fraction;
use crate::core::traits::Transpose;
use crate::core::{
    context::{
        measures, rehearsal_marks, resolved_hairpins, timeline_settings, Hairpin, Measure, MeterMap,
    },
    Attribute, Chord, ContextChange, Cue, Duration, Dynamic, DynamicGesture, EventContent,
    MetadataKey, MetadataValue, MidiEvent, MusicalEvent, NoteSource, Part, Pitch, Score, Timeline,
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

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum PerformanceArticulation {
    #[default]
    Normal,
    Staccato,
    Staccatissimo,
    Tenuto,
    Marcato,
    Pizzicato,
    Tremolo,
    Harmonic,
    ConSord,
    Muted,
}

impl PerformanceArticulation {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Normal => "normal",
            Self::Staccato => "staccato",
            Self::Staccatissimo => "staccatissimo",
            Self::Tenuto => "tenuto",
            Self::Marcato => "marcato",
            Self::Pizzicato => "pizzicato",
            Self::Tremolo => "tremolo",
            Self::Harmonic => "harmonic",
            Self::ConSord => "con_sord",
            Self::Muted => "muted",
        }
    }
}

#[derive(Clone)]
pub struct PerformanceNote {
    pub start: Fraction,
    /// Position before repeats are unfolded, for written-time automation.
    pub(crate) written_start: Fraction,
    pub end: Fraction,
    /// Audible release in whole notes. The written duration still ends at `end`.
    pub sounding_end: Fraction,
    pub pitch: Pitch,
    pub midi: u8,
    pub velocity: u8,
    pub pizzicato: bool,
    pub articulation: PerformanceArticulation,
    pub(crate) expression: Vec<(Fraction, f64)>,
    pub source: Option<Box<NoteSource>>,
}

impl PerformanceNote {
    pub fn expression_points(&self) -> &[(Fraction, f64)] {
        &self.expression
    }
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
    repeats: Vec<(Range<Fraction>, u8)>,
    voltas: BTreeMap<Fraction, (Fraction, Fraction)>,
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

pub(crate) struct TempoRamp {
    pub range: Range<Fraction>,
    pub from: f64,
    pub target: f64,
    pub label: String,
    pub implicit_end: bool,
}

pub(crate) fn timeline_tempos(
    timeline: &Timeline,
    context: &[ContextChange],
    duration: Fraction,
) -> Result<(BTreeMap<Fraction, f64>, Vec<TempoRamp>)> {
    let marks = timeline_settings(timeline, context, "tempos", |change| {
        match (&change.key, &change.value) {
            (MetadataKey::Tempo, MetadataValue::Number(bpm)) => Some(*bpm),
            _ => None,
        }
    })?;
    let mut ramps = Vec::new();
    let (mut previous_end, mut previous_target) = (ZERO, 120.0);
    for (range, target, label) in crate::core::context::tempo_ramps(timeline, context, duration)? {
        use std::ops::Bound::Excluded;
        if marks
            .range((Excluded(range.start), Excluded(range.end)))
            .next()
            .is_some()
        {
            return Err(invalid(
                "A static @tempo change cannot lie inside a @tempo_ramp",
            ));
        }
        // A mark at the endpoint takes over there, without changing the preceding curve.
        let from = marks
            .range(previous_end..=range.start)
            .next_back()
            .map_or(previous_target, |(_, &bpm)| bpm);
        let label = label.unwrap_or_else(|| {
            if target < from {
                "rit.".into()
            } else if target > from {
                "accel.".into()
            } else {
                String::new()
            }
        });
        previous_end = range.end;
        previous_target = target;
        ramps.push(TempoRamp {
            implicit_end: !marks.contains_key(&range.end),
            range,
            from,
            target,
            label,
        });
    }
    Ok((marks, ramps))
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

    /// Build a linear performance for full-file playback, following simple repeat signs.
    pub fn for_delivery(score: &Score) -> Result<Self> {
        Ok(Self::delivery_with_movements(score)?.0)
    }

    pub(crate) fn delivery_with_movements(
        score: &Score,
    ) -> Result<(Self, Vec<PerformanceMovement>)> {
        let (written, mut movements) = Self::from_score_with_movements(score)?;
        if movements.iter().all(|movement| movement.repeats.is_empty()) {
            return Ok((written, movements));
        }
        let mut performed = Self {
            length: ZERO,
            tracks: Vec::with_capacity(written.tracks.len()),
            tempos: BTreeMap::new(),
            meters: BTreeMap::new(),
        };
        for movement in &mut movements {
            let offset = performed.length;
            let mut start = movement.range.start;
            let mut segments = Vec::new();
            for (repeat, plays) in &movement.repeats {
                let end = (movement.range.start + repeat.end).checked(span())?;
                segments.push(start..end);
                start = (movement.range.start + repeat.start).checked(span())?;
                if let Some(&(first_ending, _)) = movement.voltas.get(&repeat.end) {
                    let skip = (movement.range.start + first_ending).checked(span())?;
                    segments.push(start..skip);
                    start = end;
                }
                for _ in 2..*plays {
                    segments.push(start..end);
                }
            }
            segments.push(start..movement.range.end);
            let tracks = &written.tracks[movement.tracks.clone()];
            let mut expanded: Vec<_> = tracks
                .iter()
                .map(|track| PerformanceTrack {
                    name: track.name.clone(),
                    channel: track.channel,
                    notes: Vec::new(),
                    programs: BTreeMap::new(),
                    midi_events: Vec::new(),
                })
                .collect();
            let latest_ends: Vec<Vec<_>> = tracks
                .iter()
                .map(|track| {
                    let mut latest = ZERO;
                    track
                        .notes
                        .iter()
                        .map(|note| {
                            latest = latest.max(note.sounding_end);
                            latest
                        })
                        .collect()
                })
                .collect();
            segments.retain(|segment| !segment.is_empty());

            let segment_count = segments.len();
            let mut expanded_rehearsals: BTreeMap<Fraction, Vec<String>> = BTreeMap::new();
            for (index, segment) in segments.into_iter().enumerate() {
                let at = performed.length;
                let end = (at + (segment.end - segment.start)).checked(span())?;
                let final_segment = index + 1 == segment_count;
                for (&mark_offset, labels) in &movement.rehearsal_marks {
                    let global = (movement.range.start + mark_offset).checked(span())?;
                    if global >= segment.start
                        && (global < segment.end || (final_segment && global == segment.end))
                    {
                        let local = ((at - offset) + (global - segment.start)).checked(span())?;
                        expanded_rehearsals
                            .entry(local)
                            .or_default()
                            .extend(labels.iter().cloned());
                    }
                }
                copy_settings(&written.tempos, &mut performed.tempos, &segment, at)?;
                copy_settings(&written.meters, &mut performed.meters, &segment, at)?;
                for ((source, target), ends) in tracks.iter().zip(&mut expanded).zip(&latest_ends) {
                    copy_settings(&source.programs, &mut target.programs, &segment, at)?;
                    let first_note = ends.partition_point(|&end| end <= segment.start);
                    for note in source.notes[first_note..]
                        .iter()
                        .take_while(|note| note.start < segment.end)
                    {
                        if note.sounding_end <= segment.start {
                            continue;
                        }
                        let mut note = note.clone();
                        note.written_start = note.start.max(segment.start);
                        let sounding = note.written_start..note.sounding_end.min(segment.end);
                        note.start = (at + (sounding.start - segment.start)).checked(span())?;
                        note.end =
                            (at + (note.end.min(segment.end) - segment.start)).checked(span())?;
                        note.sounding_end = (at + (sounding.end - segment.start)).checked(span())?;
                        if !note.expression.is_empty() {
                            note.expression =
                                expression_slice(&note.expression, &sounding, note.start)?;
                        }
                        target.notes.push(note);
                    }
                    let split = source
                        .midi_events
                        .partition_point(|(time, _)| *time < segment.start);
                    if segment.start != movement.range.start || at != offset {
                        let mut controls = BTreeMap::new();
                        let mut reset = None;
                        for &(_, event) in &source.midi_events[..split] {
                            match event {
                                MidiEvent::Control(121, _) => {
                                    // Keep bank, mix, sound shaping and effects, as in MPE setup.
                                    controls.retain(|cc, _| {
                                        matches!(
                                            *cc,
                                            0 | 7 | 8 | 10 | 32 | 39 | 40 | 42 | 70..=79 | 91..=95
                                        )
                                    });
                                    reset = Some(event);
                                }
                                MidiEvent::Control(controller, _) if controller < 120 => {
                                    controls.insert(controller, event);
                                }
                                MidiEvent::Bend(_) => {
                                    controls.insert(128, event);
                                }
                                _ => {}
                            }
                        }
                        // Reset controls altered inside the repeated material before restarting it.
                        for &(_, event) in &source.midi_events[split..] {
                            match event {
                                MidiEvent::Control(controller, _) if controller < 120 => {
                                    if let Some(default) = controller_default(controller) {
                                        controls
                                            .entry(controller)
                                            .or_insert(MidiEvent::Control(controller, default));
                                    }
                                }
                                MidiEvent::Bend(_) => {
                                    controls.entry(128).or_insert(MidiEvent::Bend(0));
                                }
                                _ => {}
                            }
                        }
                        debug_assert!(controls.len() <= 121);
                        target.midi_events.extend(
                            reset
                                .into_iter()
                                .chain(controls.into_values())
                                .map(|event| (at, event)),
                        );
                    }
                    for &(time, event) in &source.midi_events[split..] {
                        if time > segment.end || (!final_segment && time == segment.end) {
                            break;
                        }
                        target
                            .midi_events
                            .push(((at + (time - segment.start)).checked(span())?, event));
                    }
                }
                performed.length = end;
            }
            movement.range = offset..performed.length;
            movement.rehearsal_marks = expanded_rehearsals;
            performed.tracks.extend(expanded);
        }
        Ok((performed, movements))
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
        let mut target_budget = 1_000_000;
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
            let (mut tempos, ramps) = timeline_tempos(timeline, &ctx, duration)?;
            tempos.entry(ZERO).or_insert(120.0);
            for ramp in ramps {
                let range = ramp.range;
                let steps = ((range.end - range.start).to_f64() * 16.0)
                    .round()
                    .clamp(4.0, 32.0) as u32;
                let span_len = range.end - range.start;
                for step in 1..steps {
                    let at =
                        (range.start + span_len * Fraction::new(step, steps)).checked(span())?;
                    let phase = f64::from(step) / f64::from(steps);
                    tempos.insert(at, ramp.from + (ramp.target - ramp.from) * phase);
                }
                if ramp.implicit_end {
                    tempos.insert(range.end, ramp.target);
                }
            }
            let fermata_spans = collect_fermata_spans(timeline);
            for (start, end) in fermata_spans {
                if start >= end || start >= duration {
                    continue;
                }
                let end = end.min(duration);
                let bpm_start = tempos
                    .range(..=start)
                    .next_back()
                    .map_or(120.0, |(_, &bpm)| bpm);
                let bpm_after = tempos
                    .range(..=end)
                    .next_back()
                    .map_or(120.0, |(_, &bpm)| bpm);
                for (_, bpm) in tempos.range_mut((
                    std::ops::Bound::Excluded(start),
                    std::ops::Bound::Excluded(end),
                )) {
                    *bpm /= FERMATA_FACTOR;
                }
                tempos.insert(start, bpm_start / FERMATA_FACTOR);
                tempos.insert(end, bpm_after);
            }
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
                let part_context = part
                    .context_changes
                    .iter()
                    .map(|change| (change, part.offset));
                let part_hairpins = resolved_hairpins(part_context.clone(), duration)?;
                append_notes(
                    &mut track.notes,
                    &mut track.midi_events,
                    &part.events,
                    start,
                    &mut VoiceStyle {
                        dynamic: Dynamic::Mp,
                        return_to: None,
                        pizzicato: false,
                        pending_ties: BTreeMap::new(),
                    },
                    transposition,
                    Attack::default(),
                )?;
                apply_hairpins(
                    &mut track.notes,
                    offset,
                    &part_hairpins,
                    None,
                    &output.tempos,
                    &mut target_budget,
                )?;
                for staff in &part.staves {
                    let context = part_context.clone().chain(
                        staff
                            .context_changes
                            .iter()
                            .map(|change| (change, part.offset)),
                    );
                    let hairpins = resolved_hairpins(context, duration)?;
                    for (index, voice) in staff.voices.iter().enumerate() {
                        let first = track.notes.len();

                        append_notes(
                            &mut track.notes,
                            &mut track.midi_events,
                            &voice.events,
                            start,
                            &mut VoiceStyle {
                                dynamic: Dynamic::Mp,
                                return_to: None,
                                pizzicato: false,
                                pending_ties: BTreeMap::new(),
                            },
                            transposition,
                            Attack::default(),
                        )?;
                        apply_hairpins(
                            &mut track.notes[first..],
                            offset,
                            &hairpins,
                            Some(index),
                            &output.tempos,
                            &mut target_budget,
                        )?;
                    }
                }
                track.notes.sort_by_key(|note| note.start);
                track.midi_events.sort_by_key(|event| event.0);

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
            let cue = crate::core::context::cue(ctx.iter()).cloned();
            if let Some(cue) = &cue {
                if !cue_ids.insert(cue.id.clone()) {
                    return Err(invalid(format!(
                        "Cue '{}' identifies more than one movement",
                        cue.id
                    )));
                }
            }
            let pickup = crate::core::context::timeline_pickup(timeline, &ctx, &meters)?;
            let repeats = crate::core::context::repeat_ranges(&ctx, duration, &meters, pickup)?;
            let voltas =
                crate::core::context::volta_ranges(&ctx, &repeats, duration, &meters, pickup)?;
            movements.push(PerformanceMovement {
                name,
                range: offset..output.length,
                tracks: first_track..output.tracks.len(),
                rehearsal_marks: rehearsal_marks(timeline, &ctx)?,
                cue,
                pickup,
                repeats,
                voltas,
                meter: meters,
            });
        }
        if let Some(&end) = output.tempos.keys().chain(output.meters.keys()).max() {
            output.length = output.length.max(end);
        }
        Ok((output, movements))
    }
}

fn copy_settings<T: Copy + PartialEq>(
    source: &BTreeMap<Fraction, T>,
    target: &mut BTreeMap<Fraction, T>,
    segment: &Range<Fraction>,
    at: Fraction,
) -> Result<()> {
    if let Some((_, &value)) = source.range(..=segment.start).next_back() {
        if target
            .last_key_value()
            .is_none_or(|(_, previous)| *previous != value)
        {
            target.insert(at, value);
        }
    }
    for (&time, &value) in source.range((
        std::ops::Bound::Excluded(segment.start),
        std::ops::Bound::Excluded(segment.end),
    )) {
        target.insert((at + (time - segment.start)).checked(span())?, value);
    }
    Ok(())
}

pub(crate) fn controller_default(controller: u8) -> Option<u8> {
    match controller {
        7 => Some(100),
        8 | 10 => Some(64),
        11 => Some(127),
        1 | 64..=69 | 91..=95 => Some(0),
        _ => None,
    }
}

fn expression_slice(
    expression: &[(Fraction, f64)],
    segment: &Range<Fraction>,
    at: Fraction,
) -> Result<Vec<(Fraction, f64)>> {
    debug_assert!(segment.start < segment.end);
    let mut points = vec![(at, expression_at(expression, segment.start))];
    for &(position, gain) in expression {
        if position > segment.start && position < segment.end {
            points.push(((at + (position - segment.start)).checked(span())?, gain));
        }
    }
    points.push((
        (at + (segment.end - segment.start)).checked(span())?,
        expression_at(expression, segment.end),
    ));
    debug_assert!(points.windows(2).all(|pair| pair[0].0 < pair[1].0));
    Ok(points)
}

fn expression_at(points: &[(Fraction, f64)], at: Fraction) -> f64 {
    let later = points.partition_point(|(position, _)| *position <= at);
    match (
        later.checked_sub(1).and_then(|index| points.get(index)),
        points.get(later),
    ) {
        (Some(&(start, from)), Some(&(end, to))) => {
            from + (to - from) * ((at - start).to_f64() / (end - start).to_f64())
        }
        (Some(&(_, value)), None) | (None, Some(&(_, value))) => value,
        (None, None) => 1.0,
    }
}

fn apply_hairpins(
    notes: &mut [PerformanceNote],
    offset: Fraction,
    hairpins: &[Hairpin],
    voice: Option<usize>,
    tempos: &BTreeMap<Fraction, u32>,
    budget: &mut usize,
) -> Result<()> {
    for note in notes {
        let start = note.start - offset;
        let end = note.sounding_end - offset;
        let next = hairpins.partition_point(|pin| pin.range.end <= start);
        let mut active = hairpins[next..]
            .iter()
            .take_while(|pin| pin.range.start < end)
            .filter(|pin| pin.voice.is_none() || pin.voice == voice)
            .peekable();
        let Some(first) = active.peek() else {
            continue;
        };
        if let Some(target) = first.target.as_deref() {
            let origin = (offset + first.range.start).checked(target.source)?;
            apply_target(note, origin, target, tempos, budget)?;
            continue;
        }
        let envelope = std::mem::take(&mut note.expression);
        let mut level = f64::from(note.velocity);
        for pin in active {
            let range = &pin.range;
            let shift = if pin.crescendo { 24.0 } else { -24.0 };
            let target = (level + shift).clamp(1.0, 127.0);
            let from = range.start.max(start);
            let to = range.end.min(end);
            let at = |time: Fraction| {
                let phase = (time - range.start).to_f64() / (range.end - range.start).to_f64();
                level + (target - level) * phase
            };
            if from == start {
                note.velocity = at(from).round() as u8;
            }
            let velocity = f64::from(note.velocity);
            let onset = (offset + from).checked(span())?;
            let release = (offset + to).checked(span())?;
            if note
                .expression
                .last()
                .is_none_or(|&(time, _)| time != onset)
            {
                note.expression.push((onset, at(from) / velocity));
            }
            note.expression.push((release, at(to) / velocity));
            level = target;
        }
        if !envelope.is_empty() {
            apply_envelope(&mut note.expression, &envelope);
        }
        debug_assert!(note.expression.windows(2).all(|pair| pair[0].0 < pair[1].0));
    }
    Ok(())
}

fn apply_target(
    note: &mut PerformanceNote,
    origin: Fraction,
    target: &DynamicGesture,
    tempos: &BTreeMap<Fraction, u32>,
    budget: &mut usize,
) -> Result<()> {
    use std::ops::Bound::Excluded;

    let span = target.source;
    let end = (origin + target.duration).checked(span)?;
    if note.start < origin || note.sounding_end > end || !note.expression.is_empty() {
        return Err(ErrorSource::Music(
            "A target hairpin must contain the entire tie and cannot overlap another expression."
                .into(),
        )
        .with_span(span));
    }
    let from = u128::from(target.from.to_velocity());
    let to = u128::from(target.to.to_velocity());
    let level = |at: Fraction| -> Result<(u128, u128)> {
        debug_assert!(origin <= at && at <= end);
        let elapsed = (at - origin).checked(span)?;
        let phase = u128::from(elapsed.numerator) * u128::from(target.duration.denominator);
        let total = u128::from(elapsed.denominator) * u128::from(target.duration.numerator);
        debug_assert!(phase <= total && total > 0);
        Ok(((total - phase) * from + phase * to, total))
    };
    let (attack, total) = level(note.start)?;
    note.velocity = ((attack + total / 2) / total) as u8;
    debug_assert!((1..=127).contains(&note.velocity));
    let times = tempos.range((Excluded(note.start), Excluded(note.sounding_end)));
    let points = std::iter::once(note.start)
        .chain(times.map(|(&at, _)| at))
        .chain([note.sounding_end]);
    for at in points {
        *budget = budget.checked_sub(1).ok_or_else(|| {
            ErrorSource::Music("Target hairpins exceed the expression point limit.".into())
                .with_span(span)
        })?;
        let (value, total) = level(at)?;
        let gain = value as f64 / (total * u128::from(note.velocity)) as f64;
        note.expression.push((at, gain));
    }
    debug_assert!(note.expression.len() >= 2);
    debug_assert!(note.expression.windows(2).all(|w| w[0].0 < w[1].0));
    Ok(())
}

fn apply_envelope(curve: &mut Vec<(Fraction, f64)>, envelope: &[(Fraction, f64)]) {
    debug_assert!(envelope.len() <= 3);
    debug_assert!(curve.windows(2).all(|pair| pair[0].0 < pair[1].0));
    debug_assert!(envelope.windows(2).all(|pair| pair[0].0 < pair[1].0));
    for &(time, _) in envelope {
        if let Err(index) = curve.binary_search_by_key(&time, |&(position, _)| position) {
            let gain = expression_at(curve, time);
            curve.insert(index, (time, gain));
        }
    }
    for (time, gain) in curve {
        *gain *= expression_at(envelope, *time);
    }
}

#[derive(Default, Clone, Copy)]
struct Attack {
    staccato: bool,
    tenuto: bool,
    accent: bool,
    marcato: bool,
    staccatissimo: bool,
    portato: bool,
    harmonic: bool,
    con_sord: bool,
    muted: bool,
    trill: bool,
    tremolo: bool,
}

const FERMATA_FACTOR: f64 = 1.75;

fn collect_fermata_spans(timeline: &Timeline) -> Vec<(Fraction, Fraction)> {
    fn walk(events: &[MusicalEvent], base: Fraction, out: &mut Vec<(Fraction, Fraction)>) {
        for ev in events {
            let start = base + ev.offset;
            if ev.attributes.contains(&Attribute::Fermata) && ev.duration.fraction.numerator > 0 {
                out.push((start, start + ev.duration.fraction));
            }
            if let EventContent::Sequence(inner) = &ev.content {
                walk(inner, start, out);
            }
        }
    }
    let mut spans = Vec::new();
    for part in &timeline.parts {
        walk(&part.events, part.offset, &mut spans);
        for staff in &part.staves {
            for voice in &staff.voices {
                walk(&voice.events, part.offset, &mut spans);
            }
        }
    }
    spans.sort_unstable();
    let mut merged: Vec<(Fraction, Fraction)> = Vec::new();
    for (s, e) in spans {
        if let Some(last) = merged.last_mut() {
            if s <= last.1 {
                last.1 = last.1.max(e);
                continue;
            }
        }
        merged.push((s, e));
    }
    merged
}

struct VoiceStyle {
    dynamic: Dynamic,
    return_to: Option<Dynamic>,
    pizzicato: bool,
    pending_ties: BTreeMap<(i32, i32), (Fraction, usize)>,
}

fn append_notes(
    notes: &mut Vec<PerformanceNote>,
    midi_events: &mut Vec<(Fraction, MidiEvent)>,
    events: &[MusicalEvent],
    offset: Fraction,
    style: &mut VoiceStyle,
    transposition: i32,
    first_attack: Attack,
) -> Result<()> {
    let mut inherited = first_attack;
    for event in events {
        let attack = Attack {
            staccato: inherited.staccato || event.attributes.contains(&Attribute::Staccato),
            tenuto: inherited.tenuto || event.attributes.contains(&Attribute::Tenuto),
            accent: inherited.accent || event.attributes.contains(&Attribute::Accent),
            marcato: inherited.marcato || event.attributes.contains(&Attribute::Marcato),
            staccatissimo: inherited.staccatissimo
                || event.attributes.contains(&Attribute::Staccatissimo),
            portato: inherited.portato || event.attributes.contains(&Attribute::Portato),
            harmonic: inherited.harmonic || event.attributes.contains(&Attribute::Harmonic),
            con_sord: inherited.con_sord || event.attributes.contains(&Attribute::ConSord),
            muted: inherited.muted || event.attributes.contains(&Attribute::Muted),
            trill: inherited.trill || event.attributes.contains(&Attribute::Trill),
            tremolo: inherited.tremolo || event.attributes.contains(&Attribute::Tremolo),
        };
        if let Some(marking) = event.dynamic {
            let next = marking.trailing(style.dynamic);
            style.dynamic = marking;
            style.return_to = (next != marking).then_some(next);
        }
        let start = (offset + event.offset).checked(span())?;
        let end = (start + event.duration.fraction).checked(span())?;
        for attr in &event.attributes {
            match attr {
                Attribute::Pizzicato => style.pizzicato = true,
                Attribute::Arco => style.pizzicato = false,
                Attribute::PedalDown => midi_events.push((start, MidiEvent::Control(64, 127))),
                Attribute::PedalUp => midi_events.push((end, MidiEvent::Control(64, 0))),
                _ => {}
            }
        }
        let has_tie = event.attributes.contains(&Attribute::Tie);
        let mut append =
            |pitch: Pitch, start: Fraction, end: Fraction, ornament: bool| -> Result<()> {
                let midi = pitch.sounding_semitone() + transposition;
                if !(0..=127).contains(&midi) || start >= end {
                    return Err(invalid(format!(
                        "Unplayable note {} at {start}",
                        pitch.to_note_name()
                    )));
                }
                let mut velocity = style.dynamic.to_velocity().min(127);
                if velocity > 0 {
                    if !ornament {
                        if attack.marcato {
                            velocity = (velocity + 18).min(127);
                        } else if attack.accent {
                            velocity = (velocity + 12).min(127);
                        }
                        if attack.harmonic || attack.con_sord {
                            velocity = ((u16::from(velocity) * 3) / 4).max(1) as u8;
                        }
                        if attack.muted {
                            velocity = ((u16::from(velocity) * 4) / 5).max(1) as u8;
                        }
                    }
                    // Keep the full gate if an unusually fine written grid cannot represent its fraction.
                    let gate = if ornament {
                        None
                    } else if attack.staccatissimo {
                        Some(Fraction::new(1, 4))
                    } else if attack.muted {
                        Some(Fraction::new(1, 3))
                    } else if attack.staccato {
                        Some(Fraction::new(1, 2))
                    } else if attack.portato {
                        Some(Fraction::new(3, 4))
                    } else if attack.marcato {
                        Some(Fraction::new(4, 5))
                    } else {
                        None
                    };
                    let sounding_end = if let Some(ratio) = gate {
                        (start + (end - start) * ratio)
                            .checked(span())
                            .unwrap_or(end)
                    } else {
                        end
                    };
                    if !ornament {
                        let key = (midi, pitch.sounding_cents());
                        if let Some(&(expected, idx)) = style.pending_ties.get(&key) {
                            if expected == start {
                                notes[idx].end = notes[idx].end.max(end);
                                notes[idx].sounding_end = if has_tie {
                                    notes[idx].sounding_end.max(end)
                                } else {
                                    sounding_end
                                };
                                if has_tie {
                                    style.pending_ties.insert(key, (end, idx));
                                } else {
                                    style.pending_ties.remove(&key);
                                }
                                return Ok(());
                            }
                        }
                    }
                    let articulation = if style.pizzicato {
                        PerformanceArticulation::Pizzicato
                    } else if attack.muted {
                        PerformanceArticulation::Muted
                    } else if attack.harmonic {
                        PerformanceArticulation::Harmonic
                    } else if attack.tremolo {
                        PerformanceArticulation::Tremolo
                    } else if attack.con_sord {
                        PerformanceArticulation::ConSord
                    } else if attack.staccatissimo {
                        PerformanceArticulation::Staccatissimo
                    } else if attack.staccato {
                        PerformanceArticulation::Staccato
                    } else if attack.marcato {
                        PerformanceArticulation::Marcato
                    } else if attack.tenuto {
                        PerformanceArticulation::Tenuto
                    } else {
                        PerformanceArticulation::Normal
                    };
                    let expression = if !ornament && style.dynamic.is_fp_drop() {
                        let drop_at = (start + (sounding_end - start) * Fraction::new(1, 4))
                            .checked(span())?;
                        vec![(start, 1.0), (drop_at, 0.45), (sounding_end, 0.45)]
                    } else {
                        Vec::new()
                    };
                    let idx = notes.len();
                    notes.push(PerformanceNote {
                        start,
                        written_start: start,
                        end,
                        sounding_end: if has_tie && !ornament {
                            end
                        } else {
                            sounding_end
                        },
                        pitch,
                        midi: midi as u8,
                        velocity,
                        pizzicato: style.pizzicato,
                        articulation,
                        expression,
                        source: event.source.clone(),
                    });
                    if has_tie && !ornament {
                        style
                            .pending_ties
                            .insert((midi, pitch.sounding_cents()), (end, idx));
                    }
                }
                Ok(())
            };
        let graces: Vec<_> = event
            .attributes
            .iter()
            .filter_map(|a| match a {
                Attribute::Grace {
                    pitch, duration, ..
                } => Some((*pitch, duration.fraction)),
                _ => None,
            })
            .collect();
        let mut onset = start;
        if !graces.is_empty() {
            let written = graces
                .iter()
                .try_fold(ZERO, |sum, (_, duration)| (sum + *duration).checked(span()))?;
            let window = (written * Fraction::new(1, 4))
                .min(Fraction::new(1, 32))
                .min(event.duration.fraction * Fraction::new(1, 2));
            for (pitch, length) in graces {
                let next = (onset + window * (length / written)).checked(span())?;
                append(pitch, onset, next, true)?;
                onset = next;
            }
        }
        let mut emit_content = |pitch: Pitch, s: Fraction, e: Fraction| -> Result<()> {
            let span_len = (e - s).checked(span())?;
            if attack.trill && span_len >= Fraction::new(1, 8) {
                let step = Fraction::new(1, 32);
                let mut cur = s;
                let mut upper = false;
                while cur < e {
                    let next = (cur + step).min(e);
                    let p = if upper { pitch.transpose(2) } else { pitch };
                    append(p, cur, next, upper)?;
                    cur = next;
                    upper = !upper;
                }
                Ok(())
            } else if attack.tremolo && span_len >= Fraction::new(1, 8) {
                let step = Fraction::new(1, 32);
                let mut cur = s;
                let mut first_slice = true;
                while cur < e {
                    let next = (cur + step).min(e);
                    append(pitch, cur, next, !first_slice)?;
                    cur = next;
                    first_slice = false;
                }
                Ok(())
            } else {
                append(pitch, s, e, false)
            }
        };
        match &event.content {
            EventContent::Note(pitch) => emit_content(*pitch, onset, end)?,

            EventContent::Chord(chord) => {
                for pitch in &chord.pitches {
                    emit_content(*pitch, onset, end)?;
                }
            }
            EventContent::Sequence(inner) => append_notes(
                notes,
                midi_events,
                inner,
                start,
                style,
                transposition,
                attack,
            )?,
            EventContent::Rest => {}
        }
        if !matches!(event.content, EventContent::Sequence(_)) {
            style
                .pending_ties
                .retain(|_, (expected, _)| *expected > start);
            if let Some(prev) = style.return_to.take() {
                style.dynamic = prev;
            }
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
            let mut part = Part::default().with_staff(staff.clone());
            crate::interpreter::prepare_part(&mut part, span()).ok()?;
            Timeline::default().with_part(part)
        }
        Value::Scoped { .. } => {
            Timeline::default().with_part(crate::interpreter::target_selection(value, span())?)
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn articulation_metadata_and_precedence() {
        let mut part = Part::new(Some("Violin".into()));
        let mut add = |offset_num: u32, attrs: Vec<Attribute>| {
            let mut ev = MusicalEvent::note(Pitch::from_midi(69), Duration::quarter())
                .with_offset(Fraction::new(offset_num, 4));
            ev.attributes = attrs;
            part.add_event(ev);
        };
        add(0, vec![]);
        add(1, vec![Attribute::Tenuto]);
        add(2, vec![Attribute::Staccato, Attribute::Tenuto]);
        add(3, vec![Attribute::Tremolo, Attribute::Staccato]);
        add(4, vec![Attribute::Harmonic, Attribute::Tremolo]);
        add(5, vec![Attribute::Pizzicato, Attribute::Harmonic]);
        add(
            6,
            vec![Attribute::Arco, Attribute::ConSord, Attribute::Marcato],
        );
        add(7, vec![Attribute::Staccatissimo, Attribute::Staccato]);
        add(8, vec![Attribute::Marcato, Attribute::Tenuto]);

        let score = Score::default().with_timeline(Timeline::default().with_part(part));
        let perf = Performance::from_score(&score).unwrap();
        let notes = &perf.tracks[0].notes;
        let at = |num: u32| {
            notes
                .iter()
                .find(|n| n.start == Fraction::new(num, 4))
                .unwrap()
        };
        assert_eq!(at(0).articulation, PerformanceArticulation::Normal);
        assert_eq!(at(0).articulation.as_str(), "normal");
        assert_eq!(at(1).articulation, PerformanceArticulation::Tenuto);
        assert_eq!(at(2).articulation, PerformanceArticulation::Staccato);
        assert_eq!(at(3).articulation, PerformanceArticulation::Tremolo);
        assert_eq!(at(4).articulation, PerformanceArticulation::Harmonic);
        assert_eq!(at(5).articulation, PerformanceArticulation::Pizzicato);
        assert!(at(5).pizzicato);
        assert_eq!(at(6).articulation, PerformanceArticulation::ConSord);
        assert_eq!(at(7).articulation, PerformanceArticulation::Staccatissimo);
        assert_eq!(at(8).articulation, PerformanceArticulation::Marcato);
        assert!(at(0).expression_points().is_empty());
    }
}
