use super::{ContextChange, MetadataKey, MetadataValue, Timeline};
use crate::common::fraction::Fraction;
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::collections::BTreeMap;
use std::ops::Bound;

pub(crate) type MeterMap = BTreeMap<Fraction, (u32, u32)>;
pub(crate) type RehearsalMarks = BTreeMap<Fraction, Vec<String>>;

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
