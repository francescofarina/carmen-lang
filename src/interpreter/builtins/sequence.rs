use super::{mark_transformed, sample_below, seed_state, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{Attribute, EventContent, MusicalEvent};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::{Value, WORK_LIMIT};

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use SequenceFunction::*;
    for (function, parameters, summary) in [
        (Length, "list", "Count the items in a list."),
        (At, "list, index", "Read one item using a zero-based index."),
        (
            Range,
            "start, end",
            "Build a list of ascending integers up to, excluding, the end.",
        ),
        (
            RandomInt,
            "minimum, maximum, seed",
            "Draw a reproducible integer between two inclusive bounds.",
        ),
        (
            Choose,
            "list, seed",
            "Choose one item from a list reproducibly.",
        ),
        (
            Retrograde,
            "phrase",
            "Reverse a timed phrase, carrying durations, rests, and markings with its events.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum SequenceFunction {
    Length,
    At,
    Range,
    RandomInt,
    Choose,
    Retrograde,
}

impl BuiltinFunction for SequenceFunction {
    fn name(&self) -> &'static str {
        match self {
            Self::Length => "length",
            Self::At => "at",
            Self::Range => "range",
            Self::RandomInt => "random_int",
            Self::Choose => "choose",
            Self::Retrograde => "retrograde",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::Length, [Value::List(items)], []) => Ok(Value::Number(items.len() as f64)),
            (Self::At, [Value::List(items), Value::Number(index)], []) => {
                let index = integer(*index, "List index", *span)?;
                usize::try_from(index)
                    .ok()
                    .and_then(|index| items.get(index))
                    .cloned()
                    .ok_or_else(|| invalid("List index is out of bounds"))
            }
            (Self::Range, [Value::Number(start), Value::Number(end)], []) => {
                let start = integer(*start, "Range start", *span)?;
                let end = integer(*end, "Range end", *span)?;
                if i64::from(end) - i64::from(start) >= WORK_LIMIT as i64 {
                    return Err(invalid("Range exceeds the evaluation work limit"));
                }
                Ok(Value::List(
                    (start..end)
                        .map(|item| Value::Number(f64::from(item)))
                        .collect(),
                ))
            }
            (
                Self::RandomInt,
                [Value::Number(min), Value::Number(max), Value::Number(seed)],
                [],
            ) => {
                let min = i64::from(integer(*min, "Minimum", *span)?);
                let max = i64::from(integer(*max, "Maximum", *span)?);
                if min > max {
                    return Err(invalid("Minimum must be less than or equal to maximum"));
                }
                let sampled = min
                    + sample_below(&mut seed_state(*seed, *span)?, (max - min + 1) as u64) as i64;
                Ok(Value::Number(sampled as f64))
            }
            (Self::Choose, [Value::List(items), Value::Number(seed)], []) if !items.is_empty() => {
                let index = sample_below(&mut seed_state(*seed, *span)?, items.len() as u64);
                Ok(items[index as usize].clone())
            }
            (Self::Retrograde, [phrase], []) => {
                let mut output = phrase.clone();
                reverse_phrase(&mut output, *span)?;
                Ok(output)
            }
            _ => Err(invalid(match self {
                Self::Length => "length needs a list",
                Self::At => "at needs a list and a zero-based index",
                Self::Range => "range needs a start and end integer",
                Self::RandomInt => "random_int needs two integer bounds and an integer seed",
                Self::Choose => "choose needs a nonempty list and an integer seed",
                Self::Retrograde => "retrograde needs one timed phrase",
            })),
        }
    }
}

pub(super) fn integer(number: f64, label: &str, span: Span) -> Result<i32> {
    if number.fract() == 0.0 && (f64::from(i32::MIN)..=f64::from(i32::MAX)).contains(&number) {
        Ok(number as i32)
    } else {
        Err(
            ErrorSource::Argument(format!("{label} must be a signed 32-bit integer"))
                .with_span(span),
        )
    }
}

fn reverse_phrase(value: &mut Value, span: Span) -> Result<Fraction> {
    match value {
        Value::MusicalEvent(event) => {
            reverse_event(event, span)?;
            event.offset = Fraction::new(0, 1);
            Ok(event.total_duration())
        }
        Value::List(items) => {
            items.reverse();
            let mut offset = Fraction::new(0, 1);
            for item in items {
                let duration = reverse_phrase(item, span)?;
                if let Value::MusicalEvent(event) = item {
                    event.offset = offset;
                }
                offset = (offset + duration).checked(span)?;
            }
            Ok(offset)
        }
        _ => Err(ErrorSource::Type(
            "retrograde needs a timed event or a list of timed events".into(),
        )
        .with_span(span)),
    }
}

fn reverse_event(event: &mut MusicalEvent, span: Span) -> Result<()> {
    for attribute in &mut event.attributes {
        *attribute = match attribute {
            Attribute::SlurStart => Attribute::SlurEnd,
            Attribute::SlurEnd => Attribute::SlurStart,
            _ => attribute.clone(),
        };
    }
    mark_transformed(&mut event.source, span);
    if let EventContent::Sequence(children) = &mut event.content {
        children.reverse();
        let mut offset = Fraction::new(0, 1);
        for child in children.iter_mut() {
            reverse_event(child, span)?;
            child.offset = offset;
            offset = (offset + child.total_duration()).checked(span)?;
        }
        if let Some(last) = children.iter_mut().rev().find_map(last_leaf) {
            event.attributes.retain(|attribute| {
                if matches!(attribute, Attribute::SlurStart | Attribute::SlurEnd) {
                    if !last.attributes.contains(attribute) {
                        last.attributes.push(attribute.clone());
                    }
                    false
                } else {
                    true
                }
            });
        }
    }
    Ok(())
}

fn last_leaf(event: &mut MusicalEvent) -> Option<&mut MusicalEvent> {
    match event {
        MusicalEvent {
            content: EventContent::Sequence(children),
            ..
        } => children.iter_mut().rev().find_map(last_leaf),
        leaf => Some(leaf),
    }
}
