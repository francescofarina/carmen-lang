use super::{sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::core::Pitch;
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    for (function, parameters, summary) in [
        (Study::Tune, "pitch, cents", "Set a written pitch's tuning offset in cents."),
        (Study::Edo, "root, step, divisions", "Place a pitch in an equal division of the octave."),
        (Study::Ratio, "numerator, denominator", "Convert a positive tuning ratio into cents."),
        (Study::Scale, "root, degree, offsets, period=1200", "Play a degree of a repeating scale defined by cent offsets."),
        (Study::Tuning, "reference_hz, degree, steps", "Tune a degree from a reference frequency and the interval list of a Scala scale."),
        (Study::Counterpoint, "cantus, domains, max_leap, intervals=[0, 3, 4, 7, 8, 9]",
         "Find the least-motion counterpoint satisfying pitch domains, vertical intervals and movement rules."),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum Study {
    Tune,
    Edo,
    Ratio,
    Scale,
    Tuning,
    Counterpoint,
}

impl BuiltinFunction for Study {
    fn name(&self) -> &'static str {
        match self {
            Self::Tune => "tune",
            Self::Edo => "edo",
            Self::Ratio => "ratio_cents",
            Self::Scale => "scale_pitch",
            Self::Tuning => "tuning_pitch",
            Self::Counterpoint => "counterpoint",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::Tuning, [Value::Number(hz), Value::Number(degree), Value::List(steps)], []) => {
                let degree = integer(*degree, "Tuning degree", *span)?;
                if !hz.is_finite() || *hz <= 0.0 || steps.len() > 1200 {
                    return Err(invalid(
                        "Use a positive reference frequency and at most 1200 scale steps",
                    ));
                }
                let steps: Vec<_> = steps
                    .iter()
                    .map(|value| match value {
                        Value::Number(cents) if cents.is_finite() => Ok(*cents),
                        _ => Err(invalid("Scale steps must be finite cent values")),
                    })
                    .collect::<Result<_>>()?;
                let offset = if let Some(period) = steps.last() {
                    let count = steps.len() as i32;
                    let octave = degree.div_euclid(count);
                    let step = degree.rem_euclid(count) as usize;
                    let offset = if step == 0 { 0.0 } else { steps[step - 1] };
                    offset + f64::from(octave) * period
                } else if degree == 0 {
                    0.0
                } else {
                    return Err(invalid("A tuning without scale steps has only degree zero"));
                };
                let cents = (Pitch::cents_from_hz(*hz) + offset).round();
                if !(0.0..=12700.0).contains(&cents) {
                    return Err(invalid(
                        "The tuning degree falls outside MIDI pitches 0 to 127",
                    ));
                }
                Ok(Value::Pitch(Pitch::from_sounding_cents(cents as i32)))
            }
            (Self::Ratio, [Value::Number(numerator), Value::Number(denominator)], [])
                if numerator.is_finite()
                    && denominator.is_finite()
                    && *numerator > 0.0
                    && *denominator > 0.0 =>
            {
                Ok(Value::Number(
                    1200.0 * (numerator.log2() - denominator.log2()),
                ))
            }
            (Self::Scale, [Value::Pitch(root), Value::Number(degree), Value::List(offsets)], _) => {
                let degree = integer(*degree, "Scale degree", *span)?;
                let period = match kwargs {
                    [] => 1200.0,
                    [(name, Value::Number(period))]
                        if name == "period" && period.is_finite() && *period > 0.0 =>
                    {
                        *period
                    }
                    _ => return Err(invalid("Use a positive period in cents")),
                };
                if !(1..=1200).contains(&offsets.len())
                    || offsets.first() != Some(&Value::Number(0.0))
                {
                    return Err(invalid("A scale needs 1 to 1200 offsets beginning at zero"));
                }
                let mut previous = -1.0;
                for value in offsets {
                    match value {
                        Value::Number(offset) if *offset > previous && *offset < period => {
                            previous = *offset
                        }
                        _ => {
                            return Err(invalid(
                                "Scale offsets must increase and stay below the period",
                            ))
                        }
                    }
                }
                let length = offsets.len() as i32;
                let Value::Number(offset) = offsets[degree.rem_euclid(length) as usize] else {
                    unreachable!("scale offsets validated")
                };
                let cents = offset + f64::from(degree.div_euclid(length)) * period;
                offset_pitch(*root, cents, *span)
            }
            (Self::Tune, [Value::Pitch(pitch), Value::Number(offset)], []) => {
                let offset = integer(*offset, "Tuning offset", *span)?;
                if !(-99..=99).contains(&offset) {
                    return Err(invalid("tune uses offsets from -99 to 99 cents"));
                }
                Ok(Value::Pitch(pitch.with_cents(offset as i16)))
            }
            (
                Self::Edo,
                [Value::Pitch(root), Value::Number(step), Value::Number(divisions)],
                [],
            ) => {
                let step = integer(*step, "Scale step", *span)?;
                let divisions = integer(*divisions, "Octave divisions", *span)?;
                if !(1..=1200).contains(&divisions) {
                    return Err(invalid("Choose between 1 and 1200 octave divisions"));
                }
                offset_pitch(
                    *root,
                    1200.0 * f64::from(step) / f64::from(divisions),
                    *span,
                )
            }
            (
                Self::Counterpoint,
                [Value::List(cantus), Value::List(domains), Value::Number(leap)],
                _,
            ) => {
                let leap = integer(*leap, "Maximum leap", *span)?;
                if !(1..=24).contains(&leap) {
                    return Err(invalid("Choose a maximum leap from 1 to 24 semitones"));
                }
                let mut intervals = [false; 12];
                match kwargs {
                    [] => {
                        for interval in [0, 3, 4, 7, 8, 9] {
                            intervals[interval] = true;
                        }
                    }
                    [(name, Value::List(values))] if name == "intervals" && !values.is_empty() => {
                        for value in values {
                            let Value::Number(number) = value else {
                                return Err(invalid(
                                    "Counterpoint intervals must be numbers from 0 to 11",
                                ));
                            };
                            let index = integer(*number, "Interval", *span)? as usize;
                            *intervals.get_mut(index).ok_or_else(|| {
                                invalid("Counterpoint intervals must be from 0 to 11")
                            })? = true;
                        }
                    }
                    _ => {
                        return Err(invalid(
                            "Use intervals=[...] to supply vertical interval classes",
                        ))
                    }
                }
                solve_counterpoint(cantus, domains, leap, intervals, *span)
            }
            _ => Err(invalid(match self {
                Self::Tune => "tune needs a pitch with an octave and an integer cent offset",
                Self::Edo => {
                    "edo needs a root pitch, an integer step and the number of octave divisions"
                }
                Self::Ratio => "ratio_cents needs two positive finite numbers",
                Self::Tuning => {
                    "tuning_pitch needs a reference in Hz, a degree and a list of cent steps"
                }
                Self::Scale => {
                    "scale_pitch needs a root pitch, an integer degree and offsets in cents"
                }
                Self::Counterpoint => {
                    "counterpoint needs a cantus, one pitch domain per note and a maximum leap"
                }
            })),
        }
    }
}

fn offset_pitch(root: Pitch, offset: f64, span: Span) -> Result<Value> {
    let cents = f64::from(root.sounding_cents()) + offset.round();
    if !(0.0..=12700.0).contains(&cents) {
        return Err(ErrorSource::Argument(
            "The resulting pitch is outside the playable register".into(),
        )
        .with_span(span));
    }
    Ok(Value::Pitch(Pitch::from_sounding_cents(cents as i32)))
}

pub(super) fn playable_pitch(value: &Value) -> Option<Pitch> {
    match value {
        Value::Pitch(pitch)
            if pitch.cents() == 0 && (0..=127).contains(&pitch.sounding_semitone()) =>
        {
            Some(*pitch)
        }
        _ => None,
    }
}

fn solve_counterpoint(
    cantus: &[Value],
    domains: &[Value],
    max_leap: i32,
    intervals: [bool; 12],
    span: Span,
) -> Result<Value> {
    let invalid = |message: String| ErrorSource::Argument(message).with_span(span);
    if !(1..=512).contains(&cantus.len()) || cantus.len() != domains.len() {
        return Err(invalid(
            "Supply matching cantus and domain lists of 1 to 512 notes".into(),
        ));
    }
    let cantus = cantus
        .iter()
        .map(playable_pitch)
        .collect::<Option<Vec<_>>>()
        .ok_or_else(|| invalid("Cantus notes must be playable twelve-tone pitches".into()))?;
    let mut rows: Vec<Vec<(Pitch, i32, usize)>> = Vec::with_capacity(cantus.len());
    for (index, domain) in domains.iter().enumerate() {
        let values = match domain {
            Value::List(values) if (1..=32).contains(&values.len()) => values.as_slice(),
            Value::Pitch(_) => std::slice::from_ref(domain),
            _ => {
                return Err(invalid(format!(
                    "Domain {} needs 1 to 32 pitch choices",
                    index + 1
                )))
            }
        };
        let fixed = cantus[index].sounding_semitone();
        let mut row = Vec::new();
        for value in values {
            let pitch = playable_pitch(value).ok_or_else(|| {
                invalid(format!(
                    "Domain {} needs playable twelve-tone pitches",
                    index + 1
                ))
            })?;
            let moving = pitch.sounding_semitone();
            let vertical = moving - fixed;
            if vertical == 0 || !intervals[(vertical.unsigned_abs() % 12) as usize] {
                continue;
            }
            let Some(previous) = rows.last() else {
                row.push((pitch, 0, 0));
                continue;
            };
            let previous_fixed = cantus[index - 1].sounding_semitone();
            let next = previous
                .iter()
                .enumerate()
                .filter_map(|(parent, (prior, cost, _))| {
                    let prior = prior.sounding_semitone();
                    let prior_vertical = prior - previous_fixed;
                    let leap = moving - prior;
                    let same_direction =
                        leap != 0 && leap.signum() == (fixed - previous_fixed).signum();
                    let class = vertical.abs() % 12;
                    let parallel = same_direction
                        && matches!(class, 0 | 7)
                        && class == prior_vertical.abs() % 12;
                    (!parallel
                        && vertical.signum() == prior_vertical.signum()
                        && leap.abs() <= max_leap)
                        .then_some((cost + leap.abs(), parent))
                })
                .min();
            if let Some((cost, parent)) = next {
                row.push((pitch, cost, parent));
            }
        }
        if row.is_empty() {
            return Err(invalid(format!(
                "No counterpoint reaches note {} under these constraints",
                index + 1
            )));
        }
        rows.push(row);
    }
    let mut index = rows
        .last()
        .unwrap()
        .iter()
        .enumerate()
        .min_by_key(|(_, (_, cost, _))| *cost)
        .unwrap()
        .0;
    let mut result = Vec::with_capacity(rows.len());
    for row in rows.into_iter().rev() {
        let (pitch, _, parent) = row[index];
        result.push(Value::Pitch(pitch));
        index = parent;
    }
    result.reverse();
    Ok(Value::List(result))
}
