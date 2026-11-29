use super::{ContextChange, Timeline};
use crate::common::fraction::Fraction;
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::collections::BTreeMap;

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
