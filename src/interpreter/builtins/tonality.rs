use super::phrases::flatten_events;
use super::sequence::integer;
use super::study::playable_pitch;
use super::{mark_transformed, seed_state, BuiltinFunction, BuiltinRegistry};
use crate::common::fraction::Fraction;
use crate::core::traits::Transpose;
use crate::core::{Chord, Duration, EventContent, MusicalEvent, Pitch};
use crate::errors::{AddSpan, ErrorSource, Result, Span};
use crate::interpreter::Value;

pub(super) fn register(registry: &mut BuiltinRegistry) {
    use TonalityBuiltin::*;
    for (function, parameters, summary) in [
        (
            Scale,
            "root, name, octaves=1",
            "Generate an ascending scale or mode from root across one or more octaves.",
        ),
        (ListScales, "", "Return all supported scale and mode names."),
        (
            ChordBuild,
            "root, quality, inversion=0, drop=0",
            "Build a chord from root and quality with optional inversion and drop voicing.",
        ),
        (ListChords, "", "Return all supported chord quality names."),
        (
            InvertChord,
            "chord, steps",
            "Invert a chord upward (positive steps) or downward (negative steps) by octaves.",
        ),
        (
            DropVoicing,
            "chord, drop",
            "Apply drop-2, drop-3, or drop-2-4 voicing to a chord.",
        ),
        (
            Arpeggiate,
            "chord_or_phrase, pattern=\"up\", step=1/8",
            "Turn a chord or chord phrase into a rhythmic arpeggiated phrase.",
        ),
        (
            TonalityMap,
            "target, scale_or_chords, mode=\"closest\"",
            "Map pitches, chords, or phrases onto a target scale or per-event chord/scale list.",
        ),
        (
            HarmonicPath,
            "phrase, chords, keep_contour=true",
            "Map a melodic phrase across a chord progression while preserving melodic contour.",
        ),
        (
            Ambitus,
            "target, low, high, mode=\"fold\"",
            "Constrain pitches or a phrase into [low, high] using fold, clamp, or reflect.",
        ),
    ] {
        registry.register(Box::new(function), parameters, summary);
    }
}

enum TonalityBuiltin {
    Scale,
    ListScales,
    ChordBuild,
    ListChords,
    InvertChord,
    DropVoicing,
    Arpeggiate,
    TonalityMap,
    HarmonicPath,
    Ambitus,
}

pub(super) const SCALES: &[(&str, &[u8])] = &[
    ("acoustic", &[0, 2, 4, 6, 7, 9, 10]),
    ("aeolian", &[0, 2, 3, 5, 7, 8, 10]),
    ("altered", &[0, 1, 3, 4, 6, 8, 10]),
    ("bhairav", &[0, 1, 4, 5, 7, 8, 11]),
    ("blues", &[0, 3, 5, 6, 7, 10]),
    ("chromatic", &[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]),
    ("dorian", &[0, 2, 3, 5, 7, 9, 10]),
    ("double_harmonic", &[0, 1, 4, 5, 7, 8, 11]),
    ("enigmatic", &[0, 1, 4, 6, 8, 10, 11]),
    ("harmonic_minor", &[0, 2, 3, 5, 7, 8, 11]),
    ("hirajoshi", &[0, 2, 3, 7, 8]),
    ("hungarian_minor", &[0, 2, 3, 6, 7, 8, 11]),
    ("in_sen", &[0, 1, 5, 7, 10]),
    ("ionian", &[0, 2, 4, 5, 7, 9, 11]),
    ("iwato", &[0, 1, 5, 6, 10]),
    ("kalyan", &[0, 2, 4, 6, 7, 9, 11]),
    ("locrian", &[0, 1, 3, 5, 6, 8, 10]),
    ("lydian", &[0, 2, 4, 6, 7, 9, 11]),
    ("major", &[0, 2, 4, 5, 7, 9, 11]),
    ("melodic_minor", &[0, 2, 3, 5, 7, 9, 11]),
    ("messiaen_1", &[0, 2, 4, 6, 8, 10]),
    ("messiaen_2", &[0, 1, 3, 4, 6, 7, 9, 10]),
    ("messiaen_3", &[0, 2, 3, 4, 6, 7, 8, 10, 11]),
    ("messiaen_4", &[0, 1, 2, 5, 6, 7, 8, 11]),
    ("messiaen_5", &[0, 1, 5, 6, 7, 11]),
    ("messiaen_6", &[0, 2, 4, 5, 6, 8, 10, 11]),
    ("messiaen_7", &[0, 1, 2, 3, 5, 6, 7, 8, 9, 11]),
    ("minor", &[0, 2, 3, 5, 7, 8, 10]),
    ("mixolydian", &[0, 2, 4, 5, 7, 9, 10]),
    ("natural_minor", &[0, 2, 3, 5, 7, 8, 10]),
    ("neapolitan_major", &[0, 1, 3, 5, 7, 9, 11]),
    ("neapolitan_minor", &[0, 1, 3, 5, 7, 8, 11]),
    ("octatonic_hw", &[0, 1, 3, 4, 6, 7, 9, 10]),
    ("octatonic_wh", &[0, 2, 3, 5, 6, 8, 9, 11]),
    ("pelog", &[0, 1, 3, 7, 8]),
    ("pentatonic_major", &[0, 2, 4, 7, 9]),
    ("pentatonic_minor", &[0, 3, 5, 7, 10]),
    ("phrygian", &[0, 1, 3, 5, 7, 8, 10]),
    ("phrygian_dominant", &[0, 1, 4, 5, 7, 8, 10]),
    ("prometheus", &[0, 2, 4, 6, 9, 10]),
    ("slendro", &[0, 2, 5, 7, 9]),
    ("whole_tone", &[0, 2, 4, 6, 8, 10]),
    ("yo", &[0, 2, 5, 7, 9]),
];

pub(super) const CHORDS: &[(&str, &[u8])] = &[
    ("add9", &[0, 4, 7, 14]),
    ("aug", &[0, 4, 8]),
    ("aug7", &[0, 4, 8, 10]),
    ("cluster", &[0, 1, 2, 3]),
    ("dim", &[0, 3, 6]),
    ("dim7", &[0, 3, 6, 9]),
    ("dom11", &[0, 4, 7, 10, 14, 17]),
    ("dom13", &[0, 4, 7, 10, 14, 21]),
    ("dom7", &[0, 4, 7, 10]),
    ("dom9", &[0, 4, 7, 10, 14]),
    ("half_dim7", &[0, 3, 6, 10]),
    ("maj7", &[0, 4, 7, 11]),
    ("maj9", &[0, 4, 7, 11, 14]),
    ("major", &[0, 4, 7]),
    ("min6", &[0, 3, 7, 9]),
    ("min7", &[0, 3, 7, 10]),
    ("min9", &[0, 3, 7, 10, 14]),
    ("min_maj7", &[0, 3, 7, 11]),
    ("minor", &[0, 3, 7]),
    ("power", &[0, 7]),
    ("quartal", &[0, 5, 10, 15]),
    ("quintal", &[0, 7, 14, 21]),
    ("sixth", &[0, 4, 7, 9]),
    ("sus2", &[0, 2, 7]),
    ("sus4", &[0, 5, 7]),
];

pub(super) fn find_scale(name: &str) -> Option<&'static [u8]> {
    let normalized = name.trim().to_ascii_lowercase().replace([' ', '-'], "_");
    SCALES
        .iter()
        .find(|(k, _)| *k == normalized)
        .map(|(_, intervals)| *intervals)
}

fn find_chord(name: &str) -> Option<&'static [u8]> {
    let normalized = name.trim().to_ascii_lowercase().replace([' ', '-'], "_");
    CHORDS
        .iter()
        .find(|(k, _)| *k == normalized)
        .map(|(_, intervals)| *intervals)
}

fn spell_pitch_for_root(root: Pitch, semitone_offset: i32, prefer_flat: bool) -> Pitch {
    let transposed = root.transpose(semitone_offset);
    let pc = transposed.pitch_class.0;
    let octave = transposed.octave;
    if matches!(pc, 1 | 3 | 6 | 8 | 10) {
        let (letter, acc) = if prefer_flat {
            match pc {
                1 => ("d", -1),
                3 => ("e", -1),
                6 => ("g", -1),
                8 => ("a", -1),
                10 => ("b", -1),
                _ => unreachable!(),
            }
        } else {
            match pc {
                1 => ("c", 1),
                3 => ("d", 1),
                6 => ("f", 1),
                8 => ("g", 1),
                10 => ("a", 1),
                _ => unreachable!(),
            }
        };
        if let Ok(spelled) = Pitch::from_note_name(letter, acc, octave) {
            return spelled;
        }
    }
    transposed
}

fn prefers_flats(root: Pitch, scale_or_chord: &str) -> bool {
    let src = root.source().to_ascii_lowercase();
    src.contains('b')
        || root.pitch_class.0 == 5
        || matches!(
            scale_or_chord,
            "minor" | "natural_minor" | "aeolian" | "dorian" | "phrygian" | "locrian" | "blues"
        ) && matches!(root.pitch_class.0, 0 | 2 | 5 | 7 | 10 | 3 | 8)
}

impl BuiltinFunction for TonalityBuiltin {
    fn name(&self) -> &'static str {
        match self {
            Self::Scale => "scale",
            Self::ListScales => "list_scales",
            Self::ChordBuild => "chord",
            Self::ListChords => "list_chords",
            Self::InvertChord => "invert_chord",
            Self::DropVoicing => "drop_voicing",
            Self::Arpeggiate => "arpeggiate",
            Self::TonalityMap => "tonality_map",
            Self::HarmonicPath => "harmonic_path",
            Self::Ambitus => "ambitus",
        }
    }

    fn call(&self, args: &[Value], kwargs: &[(String, Value)], span: &Span) -> Result<Value> {
        let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(*span);
        match (self, args, kwargs) {
            (Self::ListScales, [], []) => Ok(Value::List(
                SCALES
                    .iter()
                    .map(|(k, _)| Value::String((*k).to_string()))
                    .collect(),
            )),
            (Self::ListChords, [], []) => Ok(Value::List(
                CHORDS
                    .iter()
                    .map(|(k, _)| Value::String((*k).to_string()))
                    .collect(),
            )),
            (Self::Scale, args, kwargs) => {
                let (root, name, octaves) = match (args, kwargs) {
                    ([Value::Pitch(r), Value::String(n)], []) => (*r, n.as_str(), 1),
                    ([Value::Pitch(r), Value::String(n)], [(k, Value::Number(o))])
                        if k == "octaves" =>
                    {
                        (*r, n.as_str(), integer(*o, "Octaves", *span)?)
                    }
                    ([Value::Pitch(r), Value::String(n), Value::Number(o)], []) => {
                        (*r, n.as_str(), integer(*o, "Octaves", *span)?)
                    }
                    _ => return Err(invalid("Use scale(root_pitch, scale_name, octaves=1)")),
                };
                if !(1..=8).contains(&octaves) {
                    return Err(invalid("scale octaves must be between 1 and 8"));
                }
                let intervals = find_scale(name).ok_or_else(|| {
                    invalid(&format!(
                        "Unknown scale '{name}'. Call list_scales() to inspect available scales"
                    ))
                })?;
                let flat = prefers_flats(root, name);
                let mut out = Vec::with_capacity(intervals.len() * octaves as usize);
                for oct in 0..octaves {
                    for &step in intervals {
                        out.push(Value::Pitch(spell_pitch_for_root(
                            root,
                            oct * 12 + i32::from(step),
                            flat,
                        )));
                    }
                }
                Ok(Value::List(out))
            }
            (Self::ChordBuild, args, kwargs) => {
                let (root, quality) = match args {
                    [Value::Pitch(r), Value::String(q)] => (*r, q.as_str()),
                    _ => {
                        return Err(invalid(
                            "Use chord(root_pitch, quality, inversion=0, drop=0)",
                        ))
                    }
                };
                let mut inversion = 0i32;
                let mut drop = 0i32;
                for (k, v) in kwargs {
                    match (k.as_str(), v) {
                        ("inversion", Value::Number(n)) => {
                            inversion = integer(*n, "Chord inversion", *span)?;
                        }
                        ("drop", Value::Number(n)) => {
                            drop = integer(*n, "Drop voicing", *span)?;
                        }
                        _ => return Err(invalid("chord accepts inversion=int and drop=int")),
                    }
                }
                let intervals = find_chord(quality).ok_or_else(|| {
                    invalid(&format!(
                        "Unknown chord quality '{quality}'. Call list_chords()"
                    ))
                })?;
                let flat = prefers_flats(root, quality);
                let mut pitches: Vec<Pitch> = intervals
                    .iter()
                    .map(|&s| spell_pitch_for_root(root, i32::from(s), flat))
                    .collect();
                if inversion != 0 {
                    pitches = invert_chord_pitches(&pitches, inversion);
                }
                if drop != 0 {
                    pitches = drop_voicing_pitches(&pitches, drop, *span)?;
                }
                Ok(Value::Chord(Chord { pitches }))
            }
            (Self::InvertChord, [Value::Chord(c), Value::Number(steps)], []) => {
                let steps = integer(*steps, "Inversion steps", *span)?;
                Ok(Value::Chord(Chord {
                    pitches: invert_chord_pitches(&c.pitches, steps),
                }))
            }
            (Self::DropVoicing, [Value::Chord(c), Value::Number(drop)], []) => {
                let drop = integer(*drop, "Drop voicing", *span)?;
                Ok(Value::Chord(Chord {
                    pitches: drop_voicing_pitches(&c.pitches, drop, *span)?,
                }))
            }
            (Self::Arpeggiate, args, kwargs) => arpeggiate(args, kwargs, *span),
            (Self::TonalityMap, args, kwargs) => tonality_map(args, kwargs, *span),
            (Self::HarmonicPath, args, kwargs) => harmonic_path(args, kwargs, *span),
            (Self::Ambitus, args, kwargs) => ambitus(args, kwargs, *span),
            _ => Err(invalid("Invalid arguments for tonality function")),
        }
    }
}

fn invert_chord_pitches(pitches: &[Pitch], steps: i32) -> Vec<Pitch> {
    if pitches.is_empty() || steps == 0 {
        return pitches.to_vec();
    }
    let mut sorted = pitches.to_vec();
    sorted.sort_by_key(Pitch::sounding_cents);
    if steps > 0 {
        for _ in 0..steps {
            let bottom = sorted.remove(0).transpose(12);
            sorted.push(bottom);
        }
    } else {
        for _ in 0..(-steps) {
            if let Some(top) = sorted.pop() {
                sorted.insert(0, top.transpose(-12));
            }
        }
    }
    sorted
}

fn drop_voicing_pitches(pitches: &[Pitch], drop: i32, span: Span) -> Result<Vec<Pitch>> {
    if drop == 0 {
        return Ok(pitches.to_vec());
    }
    let mut sorted = pitches.to_vec();
    sorted.sort_by_key(Pitch::sounding_cents);
    let len = sorted.len();
    if drop == 24 && len >= 4 {
        sorted[len - 2] = sorted[len - 2].transpose(-12);
        sorted[len - 4] = sorted[len - 4].transpose(-12);
    } else if drop >= 2 && (drop as usize) <= len {
        let idx = len - drop as usize;
        sorted[idx] = sorted[idx].transpose(-12);
    } else {
        return Err(ErrorSource::Argument(
            "Drop voicing requires at least that many chord notes".into(),
        )
        .with_span(span));
    }
    sorted.sort_by_key(Pitch::sounding_cents);
    Ok(sorted)
}

fn arpeggiate(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (target, mut pattern, mut step) = match args {
        [t] => (t, Value::String("up".into()), Duration::eighth()),
        [t, pat] => (t, pat.clone(), Duration::eighth()),
        [t, pat, Value::Duration(d)] => (t, pat.clone(), *d),
        _ => {
            return Err(invalid(
                "Use arpeggiate(chord_or_phrase, pattern=\"up\", step=1/8)",
            ))
        }
    };
    for (k, v) in kwargs {
        match (k.as_str(), v) {
            ("pattern", val) => pattern = val.clone(),
            ("step", Value::Duration(d)) => step = *d,
            _ => return Err(invalid("arpeggiate accepts pattern= and step=duration")),
        }
    }
    if step.fraction.numerator == 0 {
        return Err(invalid("arpeggiate step must be positive"));
    }

    let arp_chord =
        |chord: &Chord, dur: Option<Duration>, dyn_val, span: Span| -> Result<Vec<MusicalEvent>> {
            let mut sorted = chord.pitches.clone();
            sorted.sort_by_key(Pitch::sounding_cents);
            if sorted.is_empty() {
                return Ok(Vec::new());
            }
            let indices: Vec<usize> = match &pattern {
                Value::String(mode) => match mode.as_str() {
                    "up" => (0..sorted.len()).collect(),
                    "down" => (0..sorted.len()).rev().collect(),
                    "up_down" => {
                        let mut v: Vec<usize> = (0..sorted.len()).collect();
                        if sorted.len() > 2 {
                            v.extend((1..sorted.len() - 1).rev());
                        }
                        v
                    }
                    "down_up" => {
                        let mut v: Vec<usize> = (0..sorted.len()).rev().collect();
                        if sorted.len() > 2 {
                            v.extend(1..sorted.len() - 1);
                        }
                        v
                    }
                    _ => {
                        return Err(invalid(
                            "pattern string must be up, down, up_down, or down_up",
                        ))
                    }
                },
                Value::List(idxs) => idxs
                    .iter()
                    .map(|x| match x {
                        Value::Number(n) => {
                            let i = integer(*n, "Arpeggio index", span)?;
                            Ok(i.rem_euclid(sorted.len() as i32) as usize)
                        }
                        _ => Err(invalid("pattern list must contain integers")),
                    })
                    .collect::<Result<_>>()?,
                _ => return Err(invalid("pattern must be a string or list of indices")),
            };
            let note_dur = match dur {
                Some(total) => Duration {
                    fraction: (total.fraction / Fraction::new(indices.len().max(1) as u32, 1))
                        .checked(span)?,
                },
                None => step,
            };
            Ok(indices
                .into_iter()
                .map(|i| {
                    let mut ev = MusicalEvent::note(sorted[i], note_dur);
                    ev.dynamic = dyn_val;
                    ev
                })
                .collect())
        };

    let mut out = Vec::new();
    match target {
        Value::Chord(c) => {
            out = arp_chord(c, None, None, span)?;
        }
        Value::MusicalEvent(_) | Value::List(_) => {
            for ev in flatten_events(target, span)? {
                match &ev.content {
                    EventContent::Chord(c) => {
                        out.extend(arp_chord(c, Some(ev.duration), ev.dynamic, span)?);
                    }
                    _ => out.push(ev),
                }
            }
        }
        _ => return Err(invalid("arpeggiate expects a chord or timed phrase")),
    }
    let mut offset = Fraction::new(0, 1);
    for ev in &mut out {
        ev.offset = offset;
        offset = (offset + ev.duration.fraction).checked(span)?;
    }
    Ok(Value::List(
        out.into_iter().map(Value::MusicalEvent).collect(),
    ))
}

fn extract_target_pcs(val: &Value, span: Span) -> Result<Vec<u8>> {
    let mut pcs = Vec::new();
    match val {
        Value::Chord(c) => {
            for p in &c.pitches {
                if !pcs.contains(&p.pitch_class.0) {
                    pcs.push(p.pitch_class.0);
                }
            }
        }
        Value::PitchClassSet(set) => {
            let mut list: Vec<u8> = set.classes.iter().map(|pc| pc.0).collect();
            list.sort_unstable();
            pcs = list;
        }
        Value::List(items) => {
            for item in items {
                match item {
                    Value::Pitch(p) => {
                        if !pcs.contains(&p.pitch_class.0) {
                            pcs.push(p.pitch_class.0);
                        }
                    }
                    Value::PitchClass(pc) => {
                        if !pcs.contains(&pc.0) {
                            pcs.push(pc.0);
                        }
                    }
                    Value::Number(n) if n.fract() == 0.0 => {
                        let pc = (*n as i32).rem_euclid(12) as u8;
                        if !pcs.contains(&pc) {
                            pcs.push(pc);
                        }
                    }
                    _ => {
                        return Err(ErrorSource::Type(
                            "Scale/chord targets must contain pitches or pitch classes".into(),
                        )
                        .with_span(span))
                    }
                }
            }
        }
        _ => {
            return Err(ErrorSource::Type(
                "Expected a scale pitch list, chord, or pitch-class set".into(),
            )
            .with_span(span))
        }
    }
    if pcs.is_empty() {
        return Err(
            ErrorSource::Argument("Tonality target cannot be empty".into()).with_span(span),
        );
    }
    Ok(pcs)
}

fn snap_pitch_to_pcs(pitch: Pitch, pcs: &[u8], mode: &str, span: Span) -> Result<Pitch> {
    if mode == "degree" {
        let base_oct = pitch.octave;
        let idx = (i32::from(pitch.pitch_class.0)).rem_euclid(pcs.len() as i32) as usize;
        let target_pc = pcs[idx];
        let base = Pitch::from_midi(60);
        let semi = i32::from(base_oct - 4) * 12 + i32::from(target_pc);
        return Ok(base.transpose(semi));
    }
    let midi = pitch.sounding_semitone();
    let mut best_midi = midi;
    let mut best_dist = i32::MAX;
    for candidate in (midi - 12)..=(midi + 12) {
        let pc = candidate.rem_euclid(12) as u8;
        if !pcs.contains(&pc) {
            continue;
        }
        let diff = candidate - midi;
        let valid = match mode {
            "closest" => true,
            "up" => diff >= 0,
            "down" => diff <= 0,
            _ => {
                return Err(ErrorSource::Argument(
                    "tonality_map mode must be closest, up, down, or degree".into(),
                )
                .with_span(span))
            }
        };
        if valid && diff.abs() < best_dist {
            best_dist = diff.abs();
            best_midi = candidate;
        }
    }
    let delta = best_midi - midi;
    Ok(pitch.transpose(delta))
}

fn tonality_map(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let (target, mapping) = match args {
        [t, m] => (t, m),
        _ => {
            return Err(invalid(
                "Use tonality_map(target, scale_or_chords, mode=\"closest\")",
            ))
        }
    };
    let mode = match kwargs {
        [] => "closest",
        [(k, Value::String(m))] if k == "mode" => m.as_str(),
        _ => return Err(invalid("tonality_map only accepts mode=string")),
    };

    let per_event_targets: Vec<Vec<u8>> = match mapping {
        Value::List(items)
            if items.iter().all(|v| {
                matches!(
                    v,
                    Value::Chord(_) | Value::PitchClassSet(_) | Value::List(_)
                )
            }) && !items.is_empty() =>
        {
            items
                .iter()
                .map(|item| extract_target_pcs(item, span))
                .collect::<Result<Vec<_>>>()?
        }
        other => vec![extract_target_pcs(other, span)?],
    };

    fn map_value(
        val: &Value,
        targets: &[Vec<u8>],
        idx: &mut usize,
        mode: &str,
        span: Span,
    ) -> Result<Value> {
        match val {
            Value::Pitch(p) => {
                let pcs = &targets[*idx % targets.len()];
                *idx += 1;
                Ok(Value::Pitch(snap_pitch_to_pcs(*p, pcs, mode, span)?))
            }
            Value::Chord(c) => {
                let pcs = &targets[*idx % targets.len()];
                *idx += 1;
                let pitches = c
                    .pitches
                    .iter()
                    .map(|&p| snap_pitch_to_pcs(p, pcs, mode, span))
                    .collect::<Result<Vec<_>>>()?;
                Ok(Value::Chord(Chord { pitches }))
            }
            Value::MusicalEvent(ev) => {
                let mut cloned = ev.clone();
                match &mut cloned.content {
                    EventContent::Note(p) => {
                        let pcs = &targets[*idx % targets.len()];
                        *idx += 1;
                        *p = snap_pitch_to_pcs(*p, pcs, mode, span)?;
                        mark_transformed(&mut cloned.source, span);
                    }
                    EventContent::Chord(c) => {
                        let pcs = &targets[*idx % targets.len()];
                        *idx += 1;
                        for p in &mut c.pitches {
                            *p = snap_pitch_to_pcs(*p, pcs, mode, span)?;
                        }
                        mark_transformed(&mut cloned.source, span);
                    }
                    EventContent::Sequence(children) => {
                        for child in children {
                            let v = map_value(
                                &Value::MusicalEvent(child.clone()),
                                targets,
                                idx,
                                mode,
                                span,
                            )?;
                            if let Value::MusicalEvent(mapped) = v {
                                *child = mapped;
                            }
                        }
                    }
                    EventContent::Rest => {}
                }
                Ok(Value::MusicalEvent(cloned))
            }
            Value::List(items) => {
                let mapped = items
                    .iter()
                    .map(|item| map_value(item, targets, idx, mode, span))
                    .collect::<Result<Vec<_>>>()?;
                Ok(Value::List(mapped))
            }
            _ => Err(ErrorSource::Type(
                "tonality_map expects a pitch, chord, list, or timed phrase".into(),
            )
            .with_span(span)),
        }
    }

    let mut idx = 0usize;
    map_value(target, &per_event_targets, &mut idx, mode, span)
}

fn harmonic_path(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let [phrase, Value::List(chords)] = args else {
        return Err(invalid(
            "Use harmonic_path(phrase, chords, keep_contour=true)",
        ));
    };
    let keep_contour = match kwargs {
        [] => true,
        [(k, Value::Boolean(b))] if k == "keep_contour" => *b,
        _ => return Err(invalid("harmonic_path only accepts keep_contour=bool")),
    };
    if chords.is_empty() {
        return Err(invalid("harmonic_path requires at least one chord"));
    }
    let chord_pcs: Vec<Vec<u8>> = chords
        .iter()
        .map(|c| extract_target_pcs(c, span))
        .collect::<Result<Vec<_>>>()?;

    let mut events = flatten_events(phrase, span)?;
    let total_dur: f64 = events
        .iter()
        .map(|e| e.duration.to_f64())
        .sum::<f64>()
        .max(1e-9);
    let mut prev_src_cents: Option<i32> = None;
    let mut prev_out_cents: Option<i32> = None;

    for ev in &mut events {
        let progress = (ev.offset.to_f64() / total_dur).clamp(0.0, 0.999999);
        let chord_idx = (progress * chord_pcs.len() as f64) as usize;
        let pcs = &chord_pcs[chord_idx.min(chord_pcs.len() - 1)];

        match &mut ev.content {
            EventContent::Note(p) => {
                let src_cents = p.sounding_cents();
                let target_mode = if keep_contour {
                    match (prev_src_cents, prev_out_cents) {
                        (Some(ps), Some(po)) => {
                            let desired_dir = (src_cents - ps).signum();
                            let mut candidates: Vec<Pitch> = Vec::new();
                            let midi = p.sounding_semitone();
                            for m in (midi - 12)..=(midi + 12) {
                                if pcs.contains(&(m.rem_euclid(12) as u8)) {
                                    candidates.push(p.transpose(m - midi));
                                }
                            }
                            if let Some(best) = candidates.into_iter().min_by_key(|cand| {
                                let out_dir = (cand.sounding_cents() - po).signum();
                                let dir_penalty = if desired_dir != 0 && out_dir != desired_dir {
                                    2400
                                } else {
                                    0
                                };
                                dir_penalty + (cand.sounding_cents() - src_cents).abs()
                            }) {
                                *p = best;
                            }
                            None
                        }
                        _ => Some("closest"),
                    }
                } else {
                    Some("closest")
                };
                if let Some(mode) = target_mode {
                    *p = snap_pitch_to_pcs(*p, pcs, mode, span)?;
                }
                prev_src_cents = Some(src_cents);
                prev_out_cents = Some(p.sounding_cents());
                mark_transformed(&mut ev.source, span);
            }
            EventContent::Chord(c) => {
                for p in &mut c.pitches {
                    *p = snap_pitch_to_pcs(*p, pcs, "closest", span)?;
                }
                mark_transformed(&mut ev.source, span);
            }
            _ => {}
        }
    }
    let mut offset = Fraction::new(0, 1);
    for ev in &mut events {
        ev.offset = offset;
        offset = (offset + ev.duration.fraction).checked(span)?;
    }
    Ok(Value::List(
        events.into_iter().map(Value::MusicalEvent).collect(),
    ))
}

fn ambitus(args: &[Value], kwargs: &[(String, Value)], span: Span) -> Result<Value> {
    let invalid = |msg: &str| ErrorSource::Argument(msg.into()).with_span(span);
    let [target, low_val, high_val] = args else {
        return Err(invalid("Use ambitus(target, low, high, mode=\"fold\")"));
    };
    let mode = match kwargs {
        [] => "fold",
        [(k, Value::String(m))] if k == "mode" => m.as_str(),
        _ => {
            return Err(invalid(
                "ambitus only accepts mode=\"fold\"|\"clamp\"|\"reflect\"",
            ))
        }
    };
    let low =
        playable_pitch(low_val).ok_or_else(|| invalid("ambitus low must be a playable pitch"))?;
    let high =
        playable_pitch(high_val).ok_or_else(|| invalid("ambitus high must be a playable pitch"))?;
    let lo_semi = low.sounding_semitone();
    let hi_semi = high.sounding_semitone();
    if lo_semi > hi_semi {
        return Err(invalid("ambitus low pitch cannot exceed high pitch"));
    }

    let constrain_pitch = |p: Pitch| -> Result<Pitch> {
        let s = p.sounding_semitone();
        if (lo_semi..=hi_semi).contains(&s) {
            return Ok(p);
        }
        let target_semi = match mode {
            "fold" => {
                let mut cur = s;
                while cur < lo_semi && cur + 12 <= hi_semi {
                    cur += 12;
                }
                while cur > hi_semi && cur - 12 >= lo_semi {
                    cur -= 12;
                }
                cur.clamp(lo_semi, hi_semi)
            }
            "clamp" => s.clamp(lo_semi, hi_semi),
            "reflect" => {
                let span_len = (hi_semi - lo_semi).max(1);
                let mut offset = (s - lo_semi).rem_euclid(2 * span_len);
                if offset > span_len {
                    offset = 2 * span_len - offset;
                }
                lo_semi + offset
            }
            _ => return Err(invalid("ambitus mode must be fold, clamp, or reflect")),
        };
        Ok(p.transpose(target_semi - s))
    };

    fn apply(val: &Value, f: &dyn Fn(Pitch) -> Result<Pitch>, span: Span) -> Result<Value> {
        match val {
            Value::Pitch(p) => Ok(Value::Pitch(f(*p)?)),
            Value::Chord(c) => Ok(Value::Chord(Chord {
                pitches: c
                    .pitches
                    .iter()
                    .map(|&p| f(p))
                    .collect::<Result<Vec<_>>>()?,
            })),
            Value::MusicalEvent(ev) => {
                let mut cloned = ev.clone();
                match &mut cloned.content {
                    EventContent::Note(p) => {
                        *p = f(*p)?;
                        mark_transformed(&mut cloned.source, span);
                    }
                    EventContent::Chord(c) => {
                        for p in &mut c.pitches {
                            *p = f(*p)?;
                        }
                        mark_transformed(&mut cloned.source, span);
                    }
                    EventContent::Sequence(children) => {
                        for child in children {
                            if let Value::MusicalEvent(mapped) =
                                apply(&Value::MusicalEvent(child.clone()), f, span)?
                            {
                                *child = mapped;
                            }
                        }
                    }
                    EventContent::Rest => {}
                }
                Ok(Value::MusicalEvent(cloned))
            }
            Value::List(items) => Ok(Value::List(
                items
                    .iter()
                    .map(|item| apply(item, f, span))
                    .collect::<Result<Vec<_>>>()?,
            )),
            _ => Err(ErrorSource::Type(
                "ambitus expects a pitch, chord, list, or timed phrase".into(),
            )
            .with_span(span)),
        }
    }

    apply(target, &constrain_pitch, span)
}

#[allow(dead_code)]
pub(super) fn pick_seed_index(seed: f64, len: usize, span: Span) -> Result<usize> {
    let mut state = seed_state(seed, span)?;
    Ok(super::sample_below(&mut state, len as u64) as usize)
}
