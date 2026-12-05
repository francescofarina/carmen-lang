use super::BuiltinFunction;
use crate::core::{Chord, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;

const MAX_VOICES: usize = 8;

pub(super) struct VoiceLead;
impl BuiltinFunction for VoiceLead {
    fn name(&self) -> &'static str {
        "voice_lead"
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |message: &str| ErrorSource::Argument(message.into()).with_span(*span);
        let ([Value::Chord(from), Value::Chord(target), Value::Pitch(low), Value::Pitch(high)], []) =
            (args, kwargs)
        else {
            return Err(invalid(
                "voice_lead needs two chords and low and high pitches",
            ));
        };
        let count = from.pitches.len();
        if !(2..=MAX_VOICES).contains(&count) || target.pitches.len() != count {
            return Err(invalid(
                "voice_lead needs two chords with the same number of pitches, from 2 to 8",
            ));
        }
        if from
            .pitches
            .iter()
            .chain(&target.pitches)
            .chain([low, high])
            .any(|pitch| pitch.cents() != 0)
        {
            return Err(invalid(
                "voice_lead uses twelve-tone chords and register bounds",
            ));
        }
        let range = low.sounding_semitone()..=high.sounding_semitone();
        let mut from: Vec<_> = from.pitches.iter().map(Pitch::sounding_semitone).collect();
        if range.is_empty()
            || ![*range.start(), *range.end()]
                .iter()
                .chain(&from)
                .all(|pitch| (0..=127).contains(pitch))
        {
            return Err(invalid("voice_lead needs an ascending MIDI-playable register and MIDI-playable source pitches"));
        }
        from.sort_unstable();
        let pitches = closest_voicing(&from, &target.pitches, range)
            .ok_or_else(|| invalid("The target chord has no voicing in this register"))?;
        Ok(Value::Chord(Chord { pitches }))
    }
}

#[derive(Clone, Copy)]
struct Voicing {
    cost: i32,
    pitches: [Pitch; MAX_VOICES],
}

fn closest_voicing(
    from: &[i32],
    target: &[Pitch],
    range: std::ops::RangeInclusive<i32>,
) -> Option<Vec<Pitch>> {
    let complete = (1 << target.len()) - 1;
    let mut best = vec![None; complete + 1];
    best[0] = Some(Voicing {
        cost: 0,
        pitches: [Pitch::from_midi(0); MAX_VOICES],
    });
    for semitone in range {
        // Descending masks keep each sounding pitch available to only one voice.
        for mask in (0..complete).rev() {
            let Some(voicing) = best[mask] else { continue };
            let voice = mask.count_ones() as usize;
            let cost = voicing.cost + (from[voice] - semitone).abs();
            for (index, pitch) in target.iter().enumerate() {
                let bit = 1 << index;
                let shift = semitone - pitch.sounding_semitone();
                if mask & bit != 0 || shift % 12 != 0 {
                    continue;
                }
                let next = &mut best[mask | bit];
                if next.is_none_or(|current| cost < current.cost) {
                    let mut update = voicing;
                    update.cost = cost;
                    update.pitches[voice] = Pitch {
                        pitch_class: pitch.pitch_class,
                        octave: (i32::from(pitch.octave) + shift / 12) as i8,
                    };
                    *next = Some(update);
                }
            }
        }
    }
    best[complete].map(|voicing| voicing.pitches[..from.len()].to_vec())
}
