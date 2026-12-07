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
        let range = low.sounding_cents()..=high.sounding_cents();
        let mut from: Vec<_> = from.pitches.iter().map(Pitch::sounding_cents).collect();
        if range.is_empty()
            || ![low, high]
                .into_iter()
                .chain(target.pitches.iter())
                .all(|pitch| (0..=127).contains(&pitch.sounding_semitone()))
            || from.iter().any(|pitch| !(-99..=12_799).contains(pitch))
        {
            return Err(invalid(
                "voice_lead needs an ascending MIDI-playable register and MIDI-playable pitches",
            ));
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
    let mut candidates: std::collections::BTreeMap<i32, Vec<(usize, Pitch)>> =
        std::collections::BTreeMap::new();
    for (index, pitch) in target.iter().enumerate() {
        for octave in -1..=9 {
            let written = Pitch { octave, ..*pitch };
            let cents = written.sounding_cents();
            if range.contains(&cents) && (0..=127).contains(&written.sounding_semitone()) {
                candidates.entry(cents).or_default().push((index, written));
            }
        }
    }
    for (cents, choices) in candidates {
        // Descending masks keep each sounding pitch available to only one voice.
        for mask in (0..complete).rev() {
            let Some(voicing) = best[mask] else { continue };
            let voice = mask.count_ones() as usize;
            let cost = voicing.cost + (from[voice] - cents).abs();
            for &(index, pitch) in &choices {
                let bit = 1 << index;
                if mask & bit != 0 {
                    continue;
                }
                let next = &mut best[mask | bit];
                if next.is_none_or(|current| cost < current.cost) {
                    let mut update = voicing;
                    update.cost = cost;
                    update.pitches[voice] = pitch;
                    *next = Some(update);
                }
            }
        }
    }
    best[complete].map(|voicing| voicing.pitches[..from.len()].to_vec())
}
