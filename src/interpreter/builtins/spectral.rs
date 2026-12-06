use super::{sequence::integer, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::{MusicalEvent, NoteSource};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;
use crate::spectrum::{partial_dynamic, PitchGrid};

pub(super) fn register(registry: &mut BuiltinRegistry) {
    registry.register(
        Box::new(SpectralVoice),
        "frames, track, duration, cents=25",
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
        let grid = match kwargs {
            [] => PitchGrid::EighthTone,
            [(name, Value::Number(cents))] if name == "cents" => match *cents {
                1.0 => PitchGrid::NearestCent,
                25.0 => PitchGrid::EighthTone,
                50.0 => PitchGrid::QuarterTone,
                _ => return Err(invalid("Choose a spectral pitch grid of 1, 25 or 50 cents")),
            },
            _ => {
                return Err(invalid(
                    "spectral_voice accepts one optional cents argument",
                ))
            }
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
                    let mut note = MusicalEvent::note(grid.quantize(hz), *duration)
                        .with_dynamic(partial_dynamic(level).0);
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
