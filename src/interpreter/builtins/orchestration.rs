use super::{
    mark_transformed, score_grid::append_transformed, sequence::integer, BuiltinFunction,
    BuiltinRegistry,
};
use crate::common::fraction::Fraction;
use crate::core::{Attribute, Duration, Dynamic, EventContent, MusicalEvent};
use crate::errors::{AddSpan, CarmenError, ErrorSource, Result, Span};
use crate::interpreter::{Value, WORK_LIMIT};
use std::collections::BTreeMap;
use std::ops::RangeInclusive;

const ZERO: Fraction = Fraction {
    numerator: 0,
    denominator: 1,
};
const MAX_PLAYERS: usize = 32;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(Box::new(OrchestrateLayers), "layers, registers, maximum_voices",
        "Assign independently timed phrases under register, sustain and ensemble density constraints.");
}

struct OrchestrateLayers;

impl BuiltinFunction for OrchestrateLayers {
    fn name(&self) -> &'static str {
        "orchestrate_layers"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let ([Value::List(layers), Value::List(registers), Value::Number(maximum)], []) =
            (args, kwargs)
        else {
            return Err(invalid(
                "Use orchestrate_layers(layers, registers, maximum_voices)",
                *span,
            ));
        };
        let ranges = registers_for(registers, *span)?;
        let maximum = integer(*maximum, "Maximum voices", *span)?;
        if !(1..=ranges.len() as i32).contains(&maximum) || layers.is_empty() {
            return Err(invalid(
                "Supply nonempty layers and a maximum between one and the number of players",
                *span,
            ));
        }
        arrange_layers(layers, &ranges, maximum, *span)
    }
}

struct Attack {
    event: MusicalEvent,
    dynamic: Dynamic,
    until: Fraction,
    eligible: u32,
    copies: u8,
    layer: usize,
    number: usize,
}

fn arrange_layers(
    layers: &[Value],
    ranges: &[RangeInclusive<i32>],
    maximum: i32,
    span: Span,
) -> Result<Value> {
    let mut attacks = Vec::new();
    let mut length = ZERO;
    let mut budget = WORK_LIMIT;
    let limit = || {
        invalid(
            "The independent orchestration exceeds the evaluation work limit",
            span,
        )
    };
    let mut changes = BTreeMap::<Fraction, i32>::new();
    for (layer, value) in layers.iter().enumerate() {
        let Value::List(items) = value else {
            return Err(invalid("Each layer needs [phrase, densities]", span));
        };
        let [phrase, Value::List(densities)] = items.as_slice() else {
            return Err(invalid("Each layer needs [phrase, densities]", span));
        };
        let mut duration = ZERO;
        let mut events = Vec::new();
        append_transformed(phrase.clone(), &mut duration, &mut events, span)?;
        if events.is_empty() {
            return Err(invalid("Every layer needs a timed phrase", span));
        }
        budget = budget
            .checked_sub(events.len().saturating_mul(ranges.len()))
            .ok_or_else(limit)?;
        length = length.max(duration);
        let mut start = ZERO;
        let mut number = 0;
        let mut dynamic = Dynamic::Mp;
        for mut event in events {
            if event.offset != start
                || event.attributes.iter().any(|attribute| {
                    matches!(
                        attribute,
                        Attribute::SlurStart
                            | Attribute::SlurEnd
                            | Attribute::Pizzicato
                            | Attribute::Arco
                    )
                })
            {
                return Err(invalid("Each layer must be contiguous and free of spanning slurs and instrument changes", span));
            }
            start = (event.offset + event.duration.fraction).checked(span)?;
            dynamic = event.dynamic.unwrap_or(dynamic);
            if matches!(event.content, EventContent::Rest) {
                continue;
            }
            let Some(Value::Number(density)) = densities.get(number) else {
                return Err(invalid(
                    format!(
                        "Layer {} needs one integer density per pitched attack",
                        layer + 1
                    ),
                    span,
                ));
            };
            number += 1;
            let copies = integer(*density, "Attack density", span)?;
            if !(0..=maximum).contains(&copies) {
                return Err(invalid(
                    format!(
                        "Layer {}, attack {number} exceeds the voice limit or has negative density",
                        layer + 1
                    ),
                    span,
                ));
            }
            if copies == 0 {
                continue;
            }
            let mut eligible = 0;
            for (player, range) in ranges.iter().enumerate() {
                if fits_register(&event, range) {
                    eligible |= 1_u32 << player;
                }
            }
            if eligible.count_ones() < copies as u32 {
                return Err(invalid(format!("Layer {}, attack {number} needs {copies} players and only {} registers fit", layer + 1, eligible.count_ones()), span));
            }
            mark_transformed(&mut event.source, span);
            *changes.entry(event.offset).or_default() += copies;
            *changes.entry(start).or_default() -= copies;
            attacks.push(Attack {
                event,
                dynamic,
                until: start,
                eligible,
                copies: copies as u8,
                layer,
                number,
            });
        }
        if number != densities.len() {
            return Err(invalid(
                format!("Layer {} needs one density per pitched attack", layer + 1),
                span,
            ));
        }
    }
    let mut active = 0;
    for (at, delta) in changes {
        active += delta;
        if active > maximum {
            return Err(invalid(
                format!("At {at}, {active} simultaneous players exceed the maximum of {maximum}"),
                span,
            ));
        }
    }
    attacks.sort_by_key(|attack| {
        (
            attack.event.offset,
            attack.eligible.count_ones(),
            attack.layer,
            attack.number,
        )
    });
    let choices = schedule(&attacks, budget, span)?;
    let mut lanes = vec![Vec::new(); ranges.len()];
    let mut ends = vec![ZERO; ranges.len()];
    let mut dynamics = vec![Dynamic::Mp; ranges.len()];
    for (attack, player) in choices {
        let attack = &attacks[attack];
        let mut event = attack.event.clone();
        append_gap(&mut lanes[player], ends[player], event.offset, span)?;
        if attack.dynamic != dynamics[player] {
            event.dynamic = Some(attack.dynamic);
        }
        dynamics[player] = attack.dynamic;
        ends[player] = attack.until;
        lanes[player].push(Value::MusicalEvent(event));
    }
    for (lane, end) in lanes.iter_mut().zip(ends) {
        append_gap(lane, end, length, span)?;
    }
    Ok(Value::List(lanes.into_iter().map(Value::List).collect()))
}

fn schedule(attacks: &[Attack], mut budget: usize, span: Span) -> Result<Vec<(usize, usize)>> {
    let slots: Vec<_> = attacks
        .iter()
        .enumerate()
        .flat_map(|(index, attack)| std::iter::repeat_n(index, attack.copies as usize))
        .collect();
    let mut remaining = vec![None; slots.len()];
    let mut ends = [ZERO; MAX_PLAYERS];
    let mut assignments: Vec<(usize, Fraction)> = Vec::new();
    let mut furthest = 0;
    while assignments.len() < slots.len() {
        budget = budget.checked_sub(1).ok_or_else(|| invalid("The assignment search exhausted its work limit. Reduce the number of overlapping layers or narrow the registers", span))?;
        let index = assignments.len();
        furthest = furthest.max(index);
        let attack = &attacks[slots[index]];
        let choices = remaining[index].get_or_insert_with(|| {
            let first = if index > 0 && slots[index - 1] == slots[index] {
                assignments[index - 1].0 + 1
            } else {
                0
            };
            ends.iter()
                .enumerate()
                .skip(first)
                .filter(|(_, end)| **end <= attack.event.offset)
                .fold(0, |free, (player, _)| {
                    free | (attack.eligible & (1_u32 << player))
                })
        });
        if *choices != 0 {
            let player = choices.trailing_zeros() as usize;
            *choices &= *choices - 1;
            assignments.push((player, std::mem::replace(&mut ends[player], attack.until)));
        } else {
            remaining[index] = None;
            let Some((player, previous)) = assignments.pop() else {
                let blocked = &attacks[slots[furthest]];
                return Err(invalid(
                    format!(
                        "No assignment fits the holds and registers at {} (layer {}, attack {})",
                        blocked.event.offset,
                        blocked.layer + 1,
                        blocked.number
                    ),
                    span,
                ));
            };
            ends[player] = previous;
        }
    }
    Ok(slots
        .into_iter()
        .zip(assignments.into_iter().map(|(player, _)| player))
        .collect())
}

fn append_gap(lane: &mut Vec<Value>, start: Fraction, end: Fraction, span: Span) -> Result<()> {
    if start < end {
        lane.push(Value::MusicalEvent(
            MusicalEvent::rest(Duration {
                fraction: (end - start).checked(span)?,
            })
            .with_offset(start),
        ));
    }
    Ok(())
}

pub(super) fn registers_for(registers: &[Value], span: Span) -> Result<Vec<RangeInclusive<i32>>> {
    if !(1..=MAX_PLAYERS).contains(&registers.len()) {
        return Err(invalid("Choose one to 32 orchestration registers", span));
    }
    registers
        .iter()
        .map(|register| {
            if let Value::List(bounds) = register {
                if let [Value::Pitch(low), Value::Pitch(high)] = bounds.as_slice() {
                    let range = low.sounding_cents()..=high.sounding_cents();
                    if !range.is_empty() {
                        return Ok(range);
                    }
                }
            }
            Err(invalid(
                "Use an ascending [low_pitch, high_pitch] register for each voice",
                span,
            ))
        })
        .collect()
}

pub(super) fn fits_register(event: &MusicalEvent, register: &RangeInclusive<i32>) -> bool {
    let fits = |pitch: &crate::core::Pitch| register.contains(&pitch.sounding_cents());
    match &event.content {
        EventContent::Note(pitch) => fits(pitch),
        EventContent::Chord(chord) => chord.pitches.iter().all(fits),
        _ => false,
    }
}

fn invalid(message: impl Into<String>, span: Span) -> CarmenError {
    ErrorSource::Argument(message.into()).with_span(span)
}
