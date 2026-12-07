use super::{sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{Duration, MusicalEvent, NoteSource, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use crate::spectrum::{partial_dynamic, PitchGrid};

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(
        Box::new(ArrangeSpectrum),
        "score, frames, first_bar, last_bar, assignments, movement_number=1",
        "Fit selected spectral tracks to existing players across the same bars.",
    );
    registry.register(
        Box::new(SpectralVoice),
        "frames, track, duration, cents=25, range=(low, high), pitches=[], min_db=-120",
        "Make a timed voice from one measured partial track, preserving missing frames as rests.",
    );
}

struct SpectralVoice;

impl BuiltinFunction for SpectralVoice {
    fn name(&self) -> &'static str {
        "spectral_voice"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let [Value::List(frames), Value::Number(track), Value::Duration(duration)] = args else {
            return Err(invalid(
                "spectral_voice needs spectral frames, a track ID and a duration",
            ));
        };
        let track = integer(*track, "Spectral track ID", *span)?;
        if track <= 0 || duration.fraction.numerator == 0 || frames.is_empty() {
            return Err(invalid(
                "Use nonempty spectral frames, a positive track ID and a positive duration",
            ));
        }
        let step = duration.fraction.checked(*span)?;
        let mut grid = PitchGrid::EighthTone;
        let mut range = 0..=12700;
        let mut palette = Vec::new();
        let mut min_db = f64::NEG_INFINITY;
        for (name, value) in kwargs {
            match (name.as_str(), value) {
                ("cents", Value::Number(cents)) => {
                    grid = match *cents {
                        1.0 => PitchGrid::NearestCent,
                        25.0 => PitchGrid::EighthTone,
                        50.0 => PitchGrid::QuarterTone,
                        _ => {
                            return Err(invalid(
                                "Choose a spectral pitch grid of 1, 25 or 50 cents",
                            ))
                        }
                    };
                }
                ("range", Value::Chord(chord)) => {
                    let [low, high] = chord.pitches.as_slice() else {
                        return Err(invalid("Give the range as (low, high)"));
                    };
                    range = low.sounding_cents()..=high.sounding_cents();
                    if range.is_empty()
                        || ![*range.start(), *range.end()]
                            .iter()
                            .all(|item| (0..=12700).contains(item))
                    {
                        return Err(invalid(
                            "Choose an increasing, playable spectral pitch range",
                        ));
                    }
                }
                ("pitches", Value::List(pitches)) if pitches.len() <= 2048 => {
                    palette = pitches
                        .iter()
                        .map(|value| match value {
                            Value::Pitch(pitch)
                                if (0..=12700).contains(&pitch.sounding_cents()) =>
                            {
                                Ok(*pitch)
                            }
                            _ => Err(invalid(
                                "Supply playable written pitches for the spectral palette",
                            )),
                        })
                        .collect::<Result<Vec<_>>>()?;
                }
                ("min_db", Value::Number(db)) if db.is_finite() => min_db = *db,
                _ => {
                    return Err(invalid(
                        "Use cents, range, pitches or min_db to fit this spectral voice",
                    ))
                }
            }
        }
        let use_palette = !palette.is_empty();
        palette.retain(|pitch| range.contains(&pitch.sounding_cents()));
        if use_palette && palette.is_empty() {
            return Err(invalid(
                "The spectral palette has no pitches inside the chosen range",
            ));
        }
        let fit = |hz: f64| -> Option<Pitch> {
            let cents = Pitch::cents_from_hz(hz);
            let near = |pitch: &Pitch| {
                ((f64::from(pitch.sounding_cents()) - cents).abs() * 1000.0).round() as i64
            };
            if use_palette {
                return palette.iter().min_by_key(|pitch| near(pitch)).copied();
            }
            let pitch = grid.quantize(hz);
            (-11..=11)
                .map(|octave| pitch.sounding_cents() + octave * 1200)
                .filter(|value| range.contains(value))
                .map(Pitch::from_sounding_cents)
                .min_by_key(near)
        };
        let mut previous = -1.0;
        let mut offset = Fraction::new(0, 1);
        let mut found = false;
        let mut events = Vec::with_capacity(frames.len());
        for frame in frames {
            let Value::List(values) = frame else {
                return Err(invalid(
                    "Expected each spectral frame to be [seconds, partials]",
                ));
            };
            let [Value::Number(time), Value::List(partials)] = values.as_slice() else {
                return Err(invalid(
                    "Expected each spectral frame to be [seconds, partials]",
                ));
            };
            if !time.is_finite() || *time < 0.0 || *time <= previous {
                return Err(invalid(
                    "Spectral frame times must be nonnegative and increasing",
                ));
            }
            previous = *time;
            let mut selected = None;
            for partial in partials {
                let Value::List(values) = partial else {
                    return Err(invalid("Expected a partial as [track ID, Hz, dBFS]"));
                };
                let [Value::Number(id), Value::Number(hz), Value::Number(level)] =
                    values.as_slice()
                else {
                    return Err(invalid("Expected a partial as [track ID, Hz, dBFS]"));
                };
                let id = integer(*id, "Spectral track ID", *span)?;
                if id <= 0 || !(20.0..=12543.854).contains(hz) || !level.is_finite() {
                    return Err(invalid(
                        "Use positive spectral track IDs, playable frequencies and finite levels",
                    ));
                }
                if id == track && selected.replace((*hz, *level)).is_some() {
                    return Err(invalid("A spectral track may appear only once per frame"));
                }
            }
            let mut event = match selected {
                Some((hz, level)) => {
                    found = true;
                    if level < min_db {
                        let mut rest = MusicalEvent::rest(*duration);
                        rest.offset = offset;
                        offset = (offset + step).checked(*span)?;
                        events.push(Value::MusicalEvent(rest));
                        continue;
                    }
                    let pitch = fit(hz).ok_or_else(|| invalid("A partial has no octave equivalent in the chosen range. Supply an explicit pitch palette"))?;
                    let mut note =
                        MusicalEvent::note(pitch, *duration).with_dynamic(partial_dynamic(level).0);
                    note.source = Some(Box::new(NoteSource {
                        authored: *span,
                        transformation: None,
                        occurrence: None,
                    }));
                    note
                }
                None => MusicalEvent::rest(*duration),
            };
            event.offset = offset;
            offset = (offset + step).checked(*span)?;
            events.push(Value::MusicalEvent(event));
        }
        if !found {
            return Err(invalid(
                "The requested spectral track is absent from these frames",
            ));
        }
        Ok(Value::List(events))
    }
}

struct ArrangeSpectrum;

impl BuiltinFunction for ArrangeSpectrum {
    fn name(&self) -> &'static str {
        "arrange_spectrum"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let [Value::Score(score), frames @ Value::List(data), Value::Number(first), Value::Number(last), Value::List(rows)] =
            args
        else {
            return Err(invalid(
                "Use arrange_spectrum(score, frames, first_bar, last_bar, assignments)",
            ));
        };
        if data.is_empty() || data.len() > 128 || !(1..=16).contains(&rows.len()) {
            return Err(invalid(
                "Choose 1 to 128 spectral frames and 1 to 16 players",
            ));
        }
        let movement = match kwargs {
            [] => 1,
            [(name, Value::Number(number))] if name == "movement_number" => {
                let number = integer(*number, "Movement number", *span)?;
                if number < 1 {
                    return Err(invalid("Choose a positive movement number"));
                }
                number as usize
            }
            _ => {
                return Err(invalid(
                    "Use the optional movement_number to select a movement",
                ))
            }
        };
        let mut voices: Vec<&Value> = Vec::new();
        let mut score = score.clone();
        for row in rows {
            let Value::List(row) = row else {
                return Err(invalid(
                    "Each assignment is [player, track, (low, high), optional pitch palette]",
                ));
            };
            let [voice @ (Value::String(_) | Value::List(_)), track @ Value::Number(_), range @ Value::Chord(_), extra @ ..] =
                row.as_slice()
            else {
                return Err(invalid(
                    "Each assignment is [player, track, (low, high), optional pitch palette]",
                ));
            };
            if voices.contains(&voice) {
                return Err(invalid("Choose each spectral player only once"));
            }
            voices.push(voice);
            let mut options = vec![("range".into(), range.clone())];
            match extra {
                [] => {}
                [palette @ Value::List(_)] => options.push(("pitches".into(), palette.clone())),
                _ => return Err(invalid("Supply at most one pitch palette per player")),
            }
            score = super::score_grid::revise_passage(
                &score,
                voice,
                *first,
                *last,
                movement,
                *span,
                |_, length| {
                    let duration = (length / Fraction::new(data.len() as u32, 1)).checked(*span)?;
                    SpectralVoice.call(
                        &[
                            frames.clone(),
                            track.clone(),
                            Value::Duration(Duration { fraction: duration }),
                        ],
                        &options,
                        span,
                    )
                },
            )?;
        }
        Ok(Value::Score(score))
    }
}
