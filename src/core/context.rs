use super::{
    ContextChange, EventContent, MetadataKey, MetadataValue, MusicalEvent, Pitch, PitchOverride,
    Timeline,
};
use crate::common::fraction::Fraction;
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::collections::BTreeMap;
use std::ops::Bound;

pub(crate) type MeterMap = BTreeMap<Fraction, (u32, u32)>;
pub(crate) type RehearsalMarks = BTreeMap<Fraction, Vec<String>>;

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
            "Pitch override for {} in {} at {} is {reason}. Update the target or remove the override.",
            edit.player, edit.section, edit.offset
        )).with_span(span)
        };
        let (&start, _) = marks
            .iter()
            .find(|(_, labels)| labels.contains(&edit.section))
            .ok_or_else(|| unresolved("missing its rehearsal mark"))?;
        let target = (start + edit.offset).checked(span)?;
        let end = marks
            .range((Bound::Excluded(start), Bound::Unbounded))
            .next()
            .map_or_else(|| timeline.total_duration(), |(&next, _)| next);
        if target >= end {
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
        let mut count = replace_pitch(&mut part.events, part.offset, target, &edit, span)?;
        for voice in part.staves.iter_mut().flat_map(|staff| &mut staff.voices) {
            count += replace_pitch(&mut voice.events, part.offset, target, &edit, span)?;
        }
        match count {
            1 => {}
            0 => return Err(unresolved("missing its written pitch")),
            _ => return Err(unresolved("ambiguous across matching notes")),
        }
    }
    Ok(())
}

fn replace_pitch(
    events: &mut [MusicalEvent],
    offset: Fraction,
    at: Fraction,
    edit: &PitchOverride,
    span: Span,
) -> Result<usize> {
    let mut count = 0;
    let replace = |pitch: &mut Pitch| {
        if pitch.written() == edit.from.written() {
            *pitch = edit.to;
            1
        } else {
            0
        }
    };
    for event in events {
        let start = (offset + event.offset).checked(span)?;
        match &mut event.content {
            EventContent::Sequence(inner) if start <= at => {
                count += replace_pitch(inner, start, at, edit, span)?
            }
            EventContent::Note(pitch) if start == at => count += replace(pitch),
            EventContent::Chord(chord) if start == at => {
                count += chord.pitches.iter_mut().map(replace).sum::<usize>()
            }
            _ => {}
        }
    }
    Ok(count)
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
        let end = nominal.min(change).min(length);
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
