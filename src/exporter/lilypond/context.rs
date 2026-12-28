use super::note_name;
use crate::common::fraction::Fraction;
use crate::core::{Clef, ContextChange, KeySignature, MetadataKey, MetadataValue};
use crate::errors::{AddSpan, ErrorSource, Position, Result, Span};
use std::collections::BTreeMap;

pub(super) type TempoMap = BTreeMap<Fraction, f64>;
pub(super) type MeterMap = BTreeMap<Fraction, (u32, u32)>;

pub(super) fn staff_commands(
    context: &[ContextChange],
    tempos: TempoMap,
    meters: Option<&MeterMap>,
) -> Result<BTreeMap<Fraction, Vec<String>>> {
    let zero = Fraction::new(0, 1);
    let span = Span::single(Position::start());
    let mut clefs = BTreeMap::from([(zero, Clef::Treble)]);
    let mut keys = BTreeMap::new();
    for change in context {
        match (&change.key, &change.value) {
            (MetadataKey::Clef, MetadataValue::Clef(clef)) => {
                clefs.insert(change.time_offset.checked(span)?, *clef);
            }
            (MetadataKey::KeySignature, MetadataValue::KeySignature(key)) => {
                keys.insert(change.time_offset.checked(span)?, key);
            }
            _ => {}
        }
    }

    let mut commands = BTreeMap::<_, Vec<String>>::new();
    for (time, clef) in clefs {
        let name = match clef {
            Clef::Treble => "treble",
            Clef::Treble8 => "\"treble_8\"",
            Clef::Bass => "bass",
            Clef::Bass8 => "\"bass_8\"",
            Clef::Alto => "alto",
            Clef::Tenor => "tenor",
        };
        commands
            .entry(time)
            .or_default()
            .push(format!("\\clef {name}"));
    }
    for (&time, &(num, den)) in meters.into_iter().flatten() {
        commands
            .entry(time)
            .or_default()
            .push(format!("\\time {num}/{den}"));
    }
    for (time, bpm) in tempos {
        if !bpm.is_finite() || bpm <= 0.0 {
            return Err(ErrorSource::Music(format!(
                "Tempo must be positive and finite, got {bpm} BPM"
            ))
            .with_span(span));
        }
        commands.entry(time).or_default().push(format_tempo(bpm));
    }
    for (time, key) in keys {
        commands.entry(time).or_default().push(format_key(key)?);
    }
    Ok(commands)
}

fn format_tempo(bpm: f64) -> String {
    if bpm.fract() == 0.0 {
        format!("\\tempo 4 = {bpm}")
    } else {
        // Keep the decimal mark; LilyPond 2.24 expects a moment, 2.26 an exact rational.
        format!(
            "\\tempo \\markup {{ \\concat {{ \\note {{4}} #1 \" = {bpm}\" }} }} \
             \\set Score.tempoWholesPerMinute = #(let ((rate (/ #e{bpm} 4))) \
             (if ((object-property 'tempoWholesPerMinute 'translation-type?) rate) \
             rate (ly:make-moment rate)))"
        )
    }
}

fn format_key(key: &KeySignature) -> Result<String> {
    let (tonic, mode) = key.tonic_and_mode().ok_or_else(|| {
        ErrorSource::Music(format!("Cannot export {key} to LilyPond"))
            .with_span(Span::single(Position::start()))
    })?;
    let mut spelling = tonic.chars();
    let letter = spelling
        .next()
        .expect("key tonic has a note letter")
        .to_ascii_lowercase();
    let accidentals = match spelling.as_str() {
        "#" => 1,
        "b" => -1,
        _ => 0,
    };
    Ok(format!("\\key {} \\{mode}", note_name(letter, accidentals)))
}
