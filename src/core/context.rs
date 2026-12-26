use super::{
    Clef, ContextChange, Cue, EventContent, KeySignature, MetadataKey, MetadataValue, MusicalEvent,
    PitchOverride, PitchTarget, Timeline,
};
use crate::common::fraction::Fraction;
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::collections::BTreeMap;
use std::ops::Bound;
use std::ops::Range;

pub(crate) type MeterMap = BTreeMap<Fraction, (u32, u32)>;
pub(crate) type RehearsalMarks = BTreeMap<Fraction, Vec<String>>;

#[derive(Default)]
pub(crate) struct StaffNotation {
    pub clefs: BTreeMap<Fraction, Clef>,
    pub keys: BTreeMap<Fraction, KeySignature>,
}

impl StaffNotation {
    pub fn from_context<'a>(
        context: impl Iterator<Item = (&'a ContextChange, Fraction)>,
    ) -> Result<Self> {
        let mut notation = Self::default();
        let span = Span::single(Position::start());
        for (change, shift) in context {
            match (&change.key, &change.value) {
                (MetadataKey::Clef, MetadataValue::Clef(clef)) => {
                    notation
                        .clefs
                        .insert((change.time_offset + shift).checked(span)?, *clef);
                }
                (MetadataKey::KeySignature, MetadataValue::KeySignature(key)) => {
                    notation
                        .keys
                        .insert((change.time_offset + shift).checked(span)?, key.clone());
                }
                _ => {}
            }
        }
        Ok(notation)
    }
}

pub(crate) fn apply_pitch_overrides(timeline: &mut Timeline, span: Span) -> Result<()> {
    let overrides: Vec<_> = timeline
        .context_changes
        .iter()
        .filter_map(|change| match &change.value {
            MetadataValue::PitchOverride(edit) => Some(edit.clone()),
            _ => None,
        })
        .collect();
    if overrides.is_empty() {
        return Ok(());
    }
    let marks = rehearsal_marks(timeline, &timeline.context_changes)?;
    for edit in overrides {
        let unresolved = |reason| {
            ErrorSource::Music(format!(
            "Pitch override for {} in {} is {reason}. Update the target or remove the override.",
            edit.player, edit.section
        ))
            .with_span(span)
        };
        let (&start, _) = marks
            .iter()
            .find(|(_, labels)| labels.contains(&edit.section))
            .ok_or_else(|| unresolved("missing its rehearsal mark"))?;
        let end = marks
            .range((Bound::Excluded(start), Bound::Unbounded))
            .next()
            .map_or_else(|| timeline.total_duration(), |(&next, _)| next);
        let target = match &edit.target {
            PitchTarget::Offset(offset) => Some((start + *offset).checked(span)?),
            PitchTarget::Anchor(_) => None,
        };
        if target.is_some_and(|target| target >= end) {
            return Err(unresolved("past the end of the section"));
        }
        let mut parts = timeline
            .parts
            .iter_mut()
            .filter(|part| part.player_id().or(part.name.as_deref()) == Some(&edit.player));
        let part = parts
            .next()
            .ok_or_else(|| unresolved("missing its player"))?;
        if parts.next().is_some() {
            return Err(unresolved("ambiguous across player parts"));
        }
        let mut matches = PitchMatches {
            section: start..end,
            target,
            candidates: 0,
            replaced: 0,
        };
        for events in std::iter::once(&mut part.events).chain(
            part.staves
                .iter_mut()
                .flat_map(|staff| &mut staff.voices)
                .map(|voice| &mut voice.events),
        ) {
            matches.replace(events, part.offset, &edit, span)?;
        }
        if matches.candidates > 1 {
            return Err(unresolved(match edit.target {
                PitchTarget::Anchor(_) => "ambiguous because the anchor is used more than once",
                PitchTarget::Offset(_) => {
                    "ambiguous because the written pitch repeats in the section; use anchor(...)"
                }
            }));
        }
        if matches.candidates == 0 && matches.target.is_none() {
            return Err(unresolved("missing its named anchor"));
        }
        match matches.replaced {
            1 => {}
            0 => return Err(unresolved("missing its written pitch")),
            _ => return Err(unresolved("ambiguous across matching notes")),
        }
    }
    Ok(())
}

struct PitchMatches {
    section: Range<Fraction>,
    target: Option<Fraction>,
    candidates: usize,
    replaced: usize,
}

impl PitchMatches {
    fn replace(
        &mut self,
        events: &mut [MusicalEvent],
        offset: Fraction,
        edit: &PitchOverride,
        span: Span,
    ) -> Result<()> {
        for event in events {
            let start = (offset + event.offset).checked(span)?;
            if start >= self.section.end {
                continue;
            }
            let pitches = match &mut event.content {
                EventContent::Sequence(inner) => {
                    self.replace(inner, start, edit, span)?;
                    continue;
                }
                EventContent::Note(pitch) => std::slice::from_mut(pitch),
                EventContent::Chord(chord) => &mut chord.pitches,
                EventContent::Rest => continue,
            };
            if start < self.section.start {
                continue;
            }
            let at = match &edit.target {
                PitchTarget::Anchor(label) => {
                    if event.anchor.as_deref() != Some(label) {
                        continue;
                    }
                    self.candidates += 1;
                    true
                }
                PitchTarget::Offset(_) => self.target == Some(start),
            };
            let mut found = false;
            for pitch in pitches
                .iter_mut()
                .filter(|pitch| pitch.written() == edit.from.written())
            {
                found = true;
                if at {
                    *pitch = edit.to;
                    self.replaced += 1;
                }
            }
            if self.target.is_some() && found {
                self.candidates += 1;
            }
        }
        Ok(())
    }
}

pub(crate) fn cue<'a>(
    context: impl DoubleEndedIterator<Item = &'a ContextChange>,
) -> Option<&'a Cue> {
    context
        .rev()
        .find_map(|change| match (&change.key, &change.value) {
            (MetadataKey::Cue, MetadataValue::Cue(cue)) => Some(cue),
            _ => None,
        })
}

pub(crate) fn rehearsal_marks(
    timeline: &Timeline,
    context: &[ContextChange],
) -> Result<RehearsalMarks> {
    let zero = Fraction::new(0, 1);
    let span = Span::single(Position::start());
    let length = timeline.total_duration().checked(span)?;
    let mut labels = BTreeMap::new();
    let mut marks = RehearsalMarks::new();
    let mut add = |changes: &[ContextChange], offset: Fraction| -> Result<()> {
        for change in changes {
            if let (MetadataKey::Rehearsal, MetadataValue::String(label)) =
                (&change.key, &change.value)
            {
                let at = (change.time_offset + offset).checked(span)?;
                if at >= length {
                    return Err(ErrorSource::Music(format!(
                        "Rehearsal mark '{label}' must start inside the movement"
                    ))
                    .with_span(span));
                }
                if let Some(previous) = labels.insert(label.clone(), at) {
                    if previous == at {
                        continue;
                    }
                    return Err(ErrorSource::Music(format!("Rehearsal mark '{label}' occurs at more than one location in this movement")).with_span(span));
                }
                marks.entry(at).or_default().push(label.clone());
            }
        }
        Ok(())
    };
    add(context, zero)?;
    for part in &timeline.parts {
        add(&part.context_changes, part.offset)?;
        for staff in &part.staves {
            add(&staff.context_changes, part.offset)?;
        }
    }
    Ok(marks)
}

pub(crate) struct Measure {
    pub start: Fraction,
    pub end: Fraction,
    pub meter: Option<(u32, u32)>,
    pub partial: bool,
}

pub(crate) fn measures(
    length: Fraction,
    meter: &MeterMap,
    pickup: Option<Fraction>,
    limit_message: &str,
) -> Result<Vec<Measure>> {
    let span = Span::single(Position::start());
    let mut start = Fraction::new(0, 1);
    let mut result = Vec::new();
    while start < length {
        // shortcut: bound retained measures, stream exceptionally large scores if needed.
        if result.len() >= 10_000 {
            return Err(ErrorSource::Music(limit_message.into()).with_span(span));
        }
        let (n, d) = meter
            .range(..=start)
            .next_back()
            .map_or((4, 4), |(_, &value)| value);
        if n == 0 || d == 0 {
            return Err(ErrorSource::Music("Invalid time signature".into()).with_span(span));
        }
        let nominal = (start + Fraction::new(n, d)).checked(span)?;
        let change = meter
            .range((Bound::Excluded(start), Bound::Unbounded))
            .next()
            .map_or(nominal, |(&at, _)| at);
        let end = nominal
            .min(change)
            .min(length)
            .min(if start.numerator == 0 {
                pickup.unwrap_or(nominal)
            } else {
                nominal
            });
        result.push(Measure {
            start,
            end,
            meter: meter.get(&start).copied(),
            partial: end < nominal,
        });
        start = end;
    }
    Ok(result)
}

pub(crate) fn timeline_pickup(
    timeline: &Timeline,
    context: &[ContextChange],
    meter: &MeterMap,
) -> Result<Option<Fraction>> {
    let mut pickups = timeline_settings(
        timeline,
        context,
        "pickup durations",
        |change| match change.value {
            MetadataValue::Pickup(length) => Some(length),
            _ => None,
        },
    )?;
    let zero = Fraction::new(0, 1);
    let pickup = pickups.remove(&zero);
    let (beats, unit) = meter.get(&zero).copied().unwrap_or((4, 4));
    if !pickups.is_empty()
        || pickup.is_some_and(|pickup| {
            pickup == zero
                || unit == 0
                || pickup >= Fraction::new(beats, unit)
                || pickup > timeline.total_duration()
                || meter.keys().any(|&at| zero < at && at < pickup)
        })
    {
        return Err(ErrorSource::Music("A pickup must start the movement, fit its opening meter, and end before any meter change".into())
            .with_span(Span::single(Position::start())));
    }
    Ok(pickup)
}

pub(crate) fn timeline_settings<T: Copy + PartialEq + std::fmt::Debug>(
    timeline: &Timeline,
    context: &[ContextChange],
    name: &str,
    setting: impl Fn(&ContextChange) -> Option<T>,
) -> Result<BTreeMap<Fraction, T>> {
    let zero = Fraction::new(0, 1);
    let span = Span::single(Position::start());
    let mut settings = BTreeMap::new();
    let mut add_scope = |changes: &[ContextChange], depth: u8, offset: Fraction| -> Result<()> {
        let mut local = BTreeMap::new();
        for change in changes {
            if let Some(value) = setting(change) {
                local.insert((change.time_offset + offset).checked(span)?, value);
            }
        }
        for (time, value) in local {
            let (current_depth, current, conflict) =
                settings.entry(time).or_insert((depth, value, None));
            if depth > *current_depth {
                (*current_depth, *current, *conflict) = (depth, value, None);
            } else if depth == *current_depth && value != *current {
                *conflict = Some(value);
            }
        }
        Ok(())
    };

    // Score, movement and timeline form a single ancestry chain, ordered broadest first.
    add_scope(context, 0, zero)?;
    for part in &timeline.parts {
        add_scope(&part.context_changes, 1, part.offset)?;
        for staff in &part.staves {
            add_scope(&staff.context_changes, 2, part.offset)?;
        }
    }

    settings
        .into_iter()
        .map(|(time, (_, value, conflict))| {
            if let Some(other) = conflict {
                return Err(ErrorSource::Music(format!(
                    "Conflicting {name} at {time} whole notes: {value:?} and {other:?}"
                ))
                .with_span(span));
            }
            Ok((time, value))
        })
        .collect()
}

pub(crate) fn hairpins<'a>(
    context: impl Iterator<Item = (&'a ContextChange, Fraction)>,
    length: Fraction,
) -> Result<Vec<(Range<Fraction>, bool)>> {
    let span = Span::single(Position::start());
    let mut result = Vec::new();
    for (change, shift) in context {
        if let MetadataValue::Hairpin(start, end, crescendo) = change.value {
            let base = (change.time_offset + shift).checked(span)?;
            let range = (base + start).checked(span)?..(base + end).checked(span)?;
            if range.end > length || range.start >= range.end {
                return Err(crate::performance::invalid(
                    "A hairpin must lie within its movement",
                ));
            }
            result.push((range, crescendo));
        }
    }
    result.sort_by_key(|(range, _)| range.start);
    if result
        .windows(2)
        .any(|pair| pair[0].0.end > pair[1].0.start)
    {
        return Err(crate::performance::invalid(
            "Hairpins on the same staff cannot overlap",
        ));
    }
    Ok(result)
}

pub(crate) fn ottavas<'a>(
    context: impl Iterator<Item = (&'a ContextChange, Fraction)>,
    length: Fraction,
) -> Result<Vec<(Range<Fraction>, i8)>> {
    let span = Span::single(Position::start());
    let mut result = Vec::new();
    for (change, shift) in context {
        if let MetadataValue::Ottava(start, end, octaves) = change.value {
            let base = (change.time_offset + shift).checked(span)?;
            let range = (base + start).checked(span)?..(base + end).checked(span)?;
            if range.end > length || range.start >= range.end {
                return Err(crate::performance::invalid(
                    "An ottava must lie within its movement",
                ));
            }
            result.push((range, octaves));
        }
    }
    result.sort_by_key(|(range, _)| range.start);
    if result
        .windows(2)
        .any(|pair| pair[0].0.end > pair[1].0.start)
    {
        return Err(crate::performance::invalid(
            "Ottavas on the same staff cannot overlap",
        ));
    }
    Ok(result)
}

pub(crate) type TempoRampSpan = (Range<Fraction>, f64, Option<String>);

pub(crate) fn tempo_ramps(
    timeline: &Timeline,
    context: &[ContextChange],
    length: Fraction,
) -> Result<Vec<TempoRampSpan>> {
    let span = Span::single(Position::start());
    let zero = Fraction::new(0, 1);
    let mut result = Vec::new();
    let mut collect = |changes: &[ContextChange], shift: Fraction| -> Result<()> {
        for change in changes {
            if let MetadataValue::TempoRamp(start, end, target_bpm, label) = &change.value {
                let base = (change.time_offset + shift).checked(span)?;
                let range = (base + *start).checked(span)?..(base + *end).checked(span)?;
                if range.end > length || range.start >= range.end {
                    return Err(crate::performance::invalid(
                        "A tempo ramp must lie within its movement",
                    ));
                }
                if !target_bpm.is_finite() || *target_bpm <= 0.0 {
                    return Err(crate::performance::invalid(format!(
                        "Tempo ramp target must be positive and finite, got {target_bpm} BPM"
                    )));
                }
                result.push((range, *target_bpm, label.clone()));
            }
        }
        Ok(())
    };
    collect(context, zero)?;
    for part in &timeline.parts {
        collect(&part.context_changes, part.offset)?;
        for staff in &part.staves {
            collect(&staff.context_changes, part.offset)?;
        }
    }
    result.sort_by_key(|(range, _, _)| range.start);
    if result
        .windows(2)
        .any(|pair| pair[0].0.end > pair[1].0.start)
    {
        return Err(crate::performance::invalid(
            "Tempo ramps cannot overlap in the same movement",
        ));
    }
    Ok(result)
}

pub(crate) fn repeat_ranges(
    context: &[ContextChange],
    length: Fraction,
    meter: &MeterMap,
    pickup: Option<Fraction>,
) -> Result<Vec<(Range<Fraction>, u8)>> {
    let span = Span::single(Position::start());
    let mut result = Vec::new();
    for change in context {
        if let MetadataValue::Repeat(start, end, plays) = change.value {
            let range = (change.time_offset + start).checked(span)?
                ..(change.time_offset + end).checked(span)?;
            result.push((range, plays));
        }
    }
    if result.is_empty() {
        return Ok(result);
    }
    result.sort_by_key(|(range, _)| (range.start, range.end));
    result.dedup();
    let bars = measures(
        length,
        meter,
        pickup,
        "Repeats are limited to 10,000 written bars",
    )?;
    for (range, _) in &result {
        if range.start >= range.end
            || bars
                .binary_search_by_key(&range.start, |bar| bar.start)
                .is_err()
            || bars
                .binary_search_by_key(&range.end, |bar| bar.end)
                .is_err()
        {
            return Err(crate::performance::invalid(
                "A repeat must begin and end at written barlines",
            ));
        }
    }
    if result
        .windows(2)
        .any(|pair| pair[0].0.end > pair[1].0.start)
    {
        return Err(crate::performance::invalid(
            "Repeat sections cannot overlap or nest",
        ));
    }
    Ok(result)
}

/// Paired alternate endings with their shared barline as the key.
pub(crate) fn volta_ranges(
    context: &[ContextChange],
    repeats: &[(Range<Fraction>, u8)],
    length: Fraction,
    meter: &MeterMap,
    pickup: Option<Fraction>,
) -> Result<BTreeMap<Fraction, (Fraction, Fraction)>> {
    let span = Span::single(Position::start());
    let mut result = BTreeMap::new();
    for change in context {
        if let MetadataValue::Volta(start, middle, end) = change.value {
            let at = |position: Fraction| (change.time_offset + position).checked(span);
            let (start, middle, end) = (at(start)?, at(middle)?, at(end)?);
            if result
                .insert(middle, (start, end))
                .is_some_and(|earlier| earlier != (start, end))
            {
                return Err(crate::performance::invalid(
                    "Alternate endings at the same barline disagree",
                ));
            }
        }
    }
    if result.is_empty() {
        return Ok(result);
    }
    let bars = measures(
        length,
        meter,
        pickup,
        "Alternate endings are limited to 10,000 bars",
    )?;
    for (&middle, &(start, end)) in &result {
        if !repeats.iter().any(|(range, plays)| {
            range.start < start && start < middle && range.end == middle && *plays == 2
        }) || start >= middle
            || middle >= end
            || bars.binary_search_by_key(&start, |bar| bar.start).is_err()
            || bars.binary_search_by_key(&end, |bar| bar.end).is_err()
            || repeats
                .iter()
                .any(|(range, _)| middle <= range.start && range.start < end)
        {
            return Err(crate::performance::invalid("Alternate endings must follow a two-pass repeat, align with bars, and finish before the next repeat"));
        }
    }
    Ok(result)
}

pub(crate) fn free_meter_spans(
    timeline: &Timeline,
    context: &[ContextChange],
    length: Fraction,
) -> Vec<Range<Fraction>> {
    let span = Span::single(Position::start());
    let mut events = BTreeMap::new();
    let mut collect = |changes: &[ContextChange], shift: Fraction| {
        for change in changes {
            if change.key == MetadataKey::TimeSignature {
                let Ok(at) = (change.time_offset + shift).checked(span) else {
                    continue;
                };
                match change.value {
                    MetadataValue::FreeMeter => {
                        events.insert(at, true);
                    }
                    MetadataValue::TimeSignature(..) => {
                        events.insert(at, false);
                    }
                    _ => {}
                }
            }
        }
    };
    let zero = Fraction::new(0, 1);
    collect(context, zero);
    for part in &timeline.parts {
        collect(&part.context_changes, part.offset);
        for staff in &part.staves {
            collect(&staff.context_changes, part.offset);
        }
    }
    let mut spans = Vec::new();
    let mut active_start: Option<Fraction> = None;
    for (at, is_free) in events {
        if at >= length {
            break;
        }
        match (active_start, is_free) {
            (None, true) => active_start = Some(at),
            (Some(start), false) => {
                if at > start {
                    spans.push(start..at);
                }
                active_start = None;
            }
            _ => {}
        }
    }
    if let Some(start) = active_start {
        if length > start {
            spans.push(start..length);
        }
    }
    spans
}

pub(crate) fn barlines(
    timeline: &Timeline,
    context: &[ContextChange],
) -> BTreeMap<Fraction, String> {
    let span = Span::single(Position::start());
    let mut out = BTreeMap::new();
    let mut collect = |changes: &[ContextChange], shift: Fraction| {
        for change in changes {
            if let (MetadataKey::Barline, MetadataValue::Barline(kind)) =
                (&change.key, &change.value)
            {
                if let Ok(at) = (change.time_offset + shift).checked(span) {
                    out.insert(at, kind.clone());
                }
            }
        }
    };
    let zero = Fraction::new(0, 1);
    collect(context, zero);
    for part in &timeline.parts {
        collect(&part.context_changes, part.offset);
        for staff in &part.staves {
            collect(&staff.context_changes, part.offset);
        }
    }
    out
}
