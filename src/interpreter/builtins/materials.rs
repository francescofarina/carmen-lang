use super::{sample_below, seed_state, sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use std::collections::BTreeMap;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    for (function, parameters, summary) in [
        (
            Material::Euclidean,
            "pulses, steps, rotation=0",
            "Distribute attacks evenly on a rotating pulse grid.",
        ),
        (
            Material::Walk,
            "start, minimum, maximum, steps, length, seed",
            "Generate a reproducible bounded walk with a supplied set of signed steps.",
        ),
        (
            Material::Matrix,
            "row",
            "Build a twelve-tone matrix from a complete pitch-class row.",
        ),
        (
            Material::Motif,
            "line, motif",
            "Find transposed motif occurrences in a line and report their one-based steps.",
        ),
        (
            Material::Intervals,
            "line",
            "Count the signed intervals between consecutive pitches.",
        ),
        (
            Material::Harmony,
            "score",
            "Read the exact times and sounding pitch classes of harmonic changes.",
        ),
        (
            Material::Profile,
            "pitch_grid",
            "Summarize the range, largest leap and note count of each grid column.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum Material {
    Euclidean,
    Walk,
    Matrix,
    Motif,
    Intervals,
    Harmony,
    Profile,
}

impl BuiltinFunction for Material {
    fn name(&self) -> &'static str {
        match self {
            Self::Euclidean => "euclidean",
            Self::Walk => "random_walk",
            Self::Matrix => "tone_row_matrix",
            Self::Motif => "motif_matches",
            Self::Intervals => "interval_histogram",
            Self::Harmony => "harmonic_changes",
            Self::Profile => "profile_grid",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::Euclidean, [Value::Number(pulses), Value::Number(steps)], _) => {
                let pulses = integer(*pulses, "Pulses", *span)?;
                let steps = integer(*steps, "Steps", *span)?;
                if !(1..=4096).contains(&steps) || !(0..=steps).contains(&pulses) {
                    return Err(invalid(
                        "Choose 1 to 4096 steps and between zero and that many pulses",
                    ));
                }
                let rotation = match kwargs {
                    [] => 0,
                    [(name, Value::Number(rotation))] if name == "rotation" => {
                        integer(*rotation, "Rotation", *span)?.rem_euclid(steps)
                    }
                    _ => return Err(invalid("Use one integer rotation")),
                };
                Ok(Value::List(
                    (0..steps)
                        .map(|index| {
                            Value::Boolean(
                                ((index - rotation).rem_euclid(steps) * pulses) % steps < pulses,
                            )
                        })
                        .collect(),
                ))
            }
            (
                Self::Walk,
                [Value::Number(start), Value::Number(low), Value::Number(high), Value::List(steps), Value::Number(length), Value::Number(seed)],
                [],
            ) => {
                let low = i64::from(integer(*low, "Minimum", *span)?);
                let high = i64::from(integer(*high, "Maximum", *span)?);
                let mut position = i64::from(integer(*start, "Start", *span)?);
                let length = integer(*length, "Length", *span)?;
                if !(low..=high).contains(&position)
                    || !(1..=4096).contains(&length)
                    || !(1..=64).contains(&steps.len())
                {
                    return Err(invalid("Choose a start inside the bounds, 1 to 64 steps and a length from 1 to 4096"));
                }
                let steps = steps
                    .iter()
                    .map(|step| match step {
                        Value::Number(step) => integer(*step, "Walk step", *span).map(i64::from),
                        _ => Err(invalid("Walk steps must be signed integers")),
                    })
                    .collect::<Result<Vec<_>>>()?;
                let mut state = seed_state(*seed, *span)?;
                let mut walk = vec![Value::Number(position as f64)];
                let mut choices = Vec::with_capacity(steps.len());
                for index in 1..length {
                    choices.clear();
                    choices.extend(
                        steps
                            .iter()
                            .map(|step| position + step)
                            .filter(|next| (low..=high).contains(next)),
                    );
                    if choices.is_empty() {
                        return Err(ErrorSource::Argument(format!(
                            "Walk has no valid move at position {}",
                            index + 1
                        ))
                        .with_span(*span));
                    }
                    position = choices[sample_below(&mut state, choices.len() as u64) as usize];
                    walk.push(Value::Number(position as f64));
                }
                Ok(Value::List(walk))
            }
            (Self::Matrix, [Value::List(row)], []) if row.len() == 12 => {
                let mut mask = 0_u16;
                let row =
                    row.iter()
                        .map(|item| {
                            let class = match item {
                                Value::Number(number) => integer(*number, "Pitch class", *span)?,
                                Value::PitchClass(class) => i32::from(class.0),
                                Value::Pitch(pitch) if pitch.cents() == 0 => {
                                    pitch.sounding_semitone().rem_euclid(12)
                                }
                                _ => return Err(invalid(
                                    "A tone row needs twelve distinct twelve-tone pitch classes",
                                )),
                            };
                            if !(0..=11).contains(&class) || mask & (1 << class) != 0 {
                                return Err(invalid(
                                    "A tone row needs twelve distinct twelve-tone pitch classes",
                                ));
                            }
                            mask |= 1 << class;
                            Ok(class)
                        })
                        .collect::<Result<Vec<_>>>()?;
                Ok(Value::List(
                    row.iter()
                        .map(|from| {
                            Value::List(
                                row.iter()
                                    .map(|to| {
                                        Value::Number(f64::from(
                                            (row[0] - from + to).rem_euclid(12),
                                        ))
                                    })
                                    .collect(),
                            )
                        })
                        .collect(),
                ))
            }
            (Self::Motif, [Value::List(line), Value::List(motif)], []) if motif.len() >= 2 => {
                let as_pitches = |notes: &[Value]| {
                    notes
                        .iter()
                        .map(|note| match note {
                            Value::Pitch(pitch) => Ok(pitch.sounding_cents()),
                            _ => Err(invalid(
                                "Motif search requires lists of pitches with octaves",
                            )),
                        })
                        .collect::<Result<Vec<_>>>()
                };
                let line = as_pitches(line)?;
                let motif = as_pitches(motif)?;
                Ok(Value::List(
                    crate::analysis::motif_occurrences(&line, &motif)
                        .into_iter()
                        .map(|index| {
                            Value::List(vec![
                                Value::Number((index + 1) as f64),
                                Value::Number(f64::from(line[index] - motif[0]) / 100.0),
                            ])
                        })
                        .collect(),
                ))
            }
            (Self::Intervals, [Value::List(line)], []) => {
                let mut counts = BTreeMap::new();
                let mut previous = None;
                for value in line {
                    let Value::Pitch(pitch) = value else {
                        return Err(invalid("Supply a list of pitches with octaves"));
                    };
                    let current = pitch.sounding_cents();
                    if let Some(previous) = previous {
                        *counts.entry(current - previous).or_insert(0_u32) += 1;
                    }
                    previous = Some(current);
                }
                Ok(Value::List(
                    counts
                        .into_iter()
                        .map(|(cents, count)| {
                            Value::List(vec![
                                Value::Number(f64::from(cents) / 100.0),
                                Value::Number(f64::from(count)),
                            ])
                        })
                        .collect(),
                ))
            }
            (Self::Harmony, [Value::Score(score)], []) => {
                let performance = crate::performance::Performance::from_score(score)?;
                Ok(Value::List(
                    crate::analysis::harmonic_changes(&performance)
                        .into_iter()
                        .map(|(time, pitches)| {
                            Value::List(vec![
                                Value::String(time.to_string()),
                                Value::List(
                                    pitches
                                        .into_iter()
                                        .map(|cents| Value::Number(f64::from(cents) / 100.0))
                                        .collect(),
                                ),
                            ])
                        })
                        .collect(),
                ))
            }
            (Self::Profile, [Value::List(rows)], []) => profile(rows, *span),
            _ => Err(invalid(match self {
                Self::Euclidean => "euclidean needs pulses and steps",
                Self::Walk => "random_walk needs start, minimum, maximum, steps, length and seed",
                Self::Matrix => "tone_row_matrix needs a list of twelve pitch classes",
                Self::Motif => "motif_matches needs a line and a motif of at least two pitches",
                Self::Intervals => "interval_histogram needs a list of pitches",
                Self::Harmony => "harmonic_changes needs a score",
                Self::Profile => "profile_grid needs a rectangular grid of pitches and rests",
            })),
        }
    }
}

fn profile(rows: &[Value], span: Span) -> Result<Value> {
    let invalid = || {
        ErrorSource::Argument("profile_grid needs a rectangular grid of pitches and rests".into())
            .with_span(span)
    };
    let Some(Value::List(first)) = rows.first() else {
        return Err(invalid());
    };
    if first.is_empty() {
        return Err(invalid());
    }
    let columns = first.len();
    let rows = rows
        .iter()
        .map(|row| match row {
            Value::List(cells)
                if cells.len() == columns
                    && cells
                        .iter()
                        .all(|value| matches!(value, Value::Pitch(_) | Value::Rest)) =>
            {
                Ok(cells)
            }
            _ => Err(invalid()),
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(Value::List(
        (0..columns)
            .map(|column| {
                let notes = rows.iter().filter_map(|row| match row[column] {
                    Value::Pitch(pitch) => Some(pitch),
                    _ => None,
                });
                let low = notes
                    .clone()
                    .min_by_key(|pitch| pitch.sounding_cents())
                    .map_or(Value::Rest, Value::Pitch);
                let high = notes
                    .clone()
                    .max_by_key(|pitch| pitch.sounding_cents())
                    .map_or(Value::Rest, Value::Pitch);
                let leap = notes
                    .clone()
                    .zip(notes.clone().skip(1))
                    .map(|(from, to)| (to.sounding_cents() - from.sounding_cents()).abs())
                    .max()
                    .unwrap_or(0);
                Value::List(vec![
                    low,
                    high,
                    Value::Number(f64::from(leap) / 100.0),
                    Value::Number(notes.count() as f64),
                ])
            })
            .collect(),
    ))
}
