//! Studio-specific JSON helpers shared with `carmen-mac`.

use crate::analysis::ScoreAnalysis;
use crate::ast::Literal;
use crate::core::traits::Transpose as _;
use crate::core::{Pitch, PitchClass, PitchClassSet, Score};
use crate::exporter::midi::MidiMpeExporter;
use crate::exporter::Exporter;
use crate::interpreter::builtins::{forte_label_for_pcs, forte_z_mate_for_pcs};
use crate::interpreter::Value;
use crate::performance::{audition_score, Performance};
use crate::EvaluationCancellation;
use serde_json::{json, Value as JsonValue};

/// Evaluate a source + expression (or expression alone) and classify it into a plot/preview payload.
pub fn evaluate_plot_json(source: &str, expression: &str) -> String {
    evaluate_plot_json_cancellable(source, expression, None)
}

/// Evaluate a standalone preview against already-expanded source. For a completed
/// workspace run, use [`value_plot_json`] instead of evaluating the source again.
pub fn evaluate_plot_json_cancellable(
    source: &str,
    expression: &str,
    signal: Option<&EvaluationCancellation>,
) -> String {
    if signal.is_some_and(EvaluationCancellation::is_cancelled) {
        return json!({"ok": false, "error": "Evaluation cancelled"}).to_string();
    }
    let trimmed_expr = expression.trim();
    if trimmed_expr.is_empty() {
        return json!({"ok": false, "error": "Enter a Carmen expression to inspect"}).to_string();
    }

    let source = if source.trim().is_empty() { "" } else { source };
    let result = super::experiment_source(source, trimmed_expr).and_then(|script| match signal {
        Some(signal) => crate::run_cancellable(&script, signal),
        None => crate::run(&script),
    });
    match result {
        Ok(value) => data_plot(&value).unwrap_or_else(|| musical_or_text_preview(&value)),
        Err(err) => json!({"ok": false, "error": err.to_string()}),
    }
    .to_string()
}

/// Classify an evaluated vector, matrix, pitch sequence or pitch-class set.
/// Other results use Studio's existing score or text presentation.
pub fn value_plot_json(value: &Value) -> Option<String> {
    data_plot(value).map(|plot| plot.to_string())
}

fn data_plot(value: &Value) -> Option<JsonValue> {
    if let Value::List(items) = value {
        if !items.is_empty() && items.iter().all(|v| matches!(v, Value::Number(_))) {
            let nums: Vec<f64> = items
                .iter()
                .filter_map(|v| match v {
                    Value::Number(n) if n.is_finite() => Some(*n),
                    _ => None,
                })
                .collect();
            if nums.len() == items.len() {
                let min = nums.iter().copied().fold(f64::INFINITY, f64::min);
                let max = nums.iter().copied().fold(f64::NEG_INFINITY, f64::max);
                return Some(json!({
                    "ok": true,
                    "kind": "numeric_vector",
                    "values": nums,
                    "min": min,
                    "max": max,
                    "display": value.to_string(),
                }));
            }
        }

        if !items.is_empty()
            && items.iter().all(|row| {
                matches!(row, Value::List(cols) if !cols.is_empty() && cols.iter().all(|c| matches!(c, Value::Number(_))))
            })
        {
            let mut rows = Vec::with_capacity(items.len());
            let mut min = f64::INFINITY;
            let mut max = f64::NEG_INFINITY;
            for item in items {
                if let Value::List(cols) = item {
                    let row_vals: Vec<f64> = cols
                        .iter()
                        .filter_map(|c| match c {
                            Value::Number(n) if n.is_finite() => {
                                min = min.min(*n);
                                max = max.max(*n);
                                Some(*n)
                            }
                            _ => None,
                        })
                        .collect();
                    rows.push(row_vals);
                }
            }
            let cols_count = rows.first().map_or(0, Vec::len);
            return Some(json!({
                "ok": true,
                "kind": "matrix_2d",
                "rows": rows,
                "rowsCount": items.len(),
                "colsCount": cols_count,
                "min": if min.is_finite() { min } else { 0.0 },
                "max": if max.is_finite() { max } else { 1.0 },
                "display": value.to_string(),
            }));
        }

        if !items.is_empty() && items.iter().all(|v| matches!(v, Value::Pitch(_))) {
            let pitches: Vec<String> = items
                .iter()
                .filter_map(|v| match v {
                    Value::Pitch(p) => Some(p.source()),
                    _ => None,
                })
                .collect();
            let midi: Vec<f64> = items
                .iter()
                .filter_map(|v| match v {
                    Value::Pitch(p) => Some(f64::from(p.sounding_cents()) / 100.0),
                    _ => None,
                })
                .collect();
            return Some(json!({
                "ok": true,
                "kind": "pitch_sequence",
                "pitches": pitches,
                "midi": midi,
                "display": value.to_string(),
            }));
        }
    }

    if let Some(pcs) = extract_pitch_class_set(value) {
        let classes: Vec<u8> = pcs.classes.iter().map(|pc| pc.0).collect();
        let prime: Vec<u8> = pcs.prime_form().classes.iter().map(|pc| pc.0).collect();
        let icv: Vec<u8> = pcs.interval_class_vector().to_vec();
        let forte = forte_label_for_pcs(&pcs);
        let z_mate = forte_z_mate_for_pcs(&pcs).map(|z| {
            json!({
                "forte": forte_label_for_pcs(&z),
                "classes": z.classes.iter().map(|pc| pc.0).collect::<Vec<_>>(),
            })
        });
        return Some(json!({
            "ok": true,
            "kind": "pitch_class_set",
            "classes": classes,
            "primeForm": prime,
            "icVector": icv,
            "forteName": forte,
            "zMate": z_mate,
            "display": value.to_string(),
        }));
    }
    None
}

fn musical_or_text_preview(value: &Value) -> JsonValue {
    if let Some(score) = audition_score(value) {
        if let Ok(perf) = Performance::from_score(&score) {
            let mut notes = Vec::new();
            for track in &perf.tracks {
                for note in &track.notes {
                    notes.push(json!({
                        "start": note.start.to_f64(),
                        "end": note.end.to_f64(),
                        "midi": f64::from(note.pitch.sounding_cents()) / 100.0,
                        "velocity": note.velocity,
                        "label": note.pitch.source(),
                    }));
                }
            }
            return json!({
                "ok": true,
                "kind": "musical_preview",
                "notes": notes,
                "wholeNotes": perf.length.to_f64(),
                "display": value.to_string(),
            });
        }
    }

    json!({
        "ok": true,
        "kind": "text",
        "display": value.to_string(),
    })
}

fn extract_pitch_class_set(value: &Value) -> Option<PitchClassSet> {
    match value {
        Value::PitchClassSet(pcs) => Some(pcs.clone()),
        Value::Set(items) if !items.is_empty() => {
            let mut classes = Vec::with_capacity(items.len());
            for item in items {
                match item {
                    Value::Pitch(p) => classes.push(p.pitch_class.0),
                    Value::PitchClass(pc) => classes.push(pc.0),
                    Value::Number(n) if n.fract() == 0.0 && (0.0..=11.0).contains(n) => {
                        classes.push(*n as u8)
                    }
                    _ => return None,
                }
            }
            Some(PitchClassSet::from_u8_values(classes))
        }
        Value::Chord(chord) => Some(chord.to_pitch_class_set()),
        _ => None,
    }
}

/// Format source cleanly and return JSON for Studio FFI.
pub fn format_source_json(source: &str) -> String {
    match super::format_source(source) {
        Ok(formatted) => json!({"ok": true, "source": formatted}).to_string(),
        Err(err) => json!({"ok": false, "error": err.to_string()}).to_string(),
    }
}

/// Safely nudge a literal pitch token at a UTF-16 range by `semitones`.
pub fn nudge_source_pitch_json(
    source: &str,
    utf16_start: usize,
    utf16_end: usize,
    semitones: i32,
) -> String {
    let Some(byte_start) = utf16_to_byte(source, utf16_start) else {
        return json!({"ok": false, "error": "Invalid UTF-16 start offset"}).to_string();
    };
    let Some(byte_end) = utf16_to_byte(source, utf16_end) else {
        return json!({"ok": false, "error": "Invalid UTF-16 end offset"}).to_string();
    };
    if byte_start >= byte_end || byte_end > source.len() {
        return json!({"ok": false, "generated": true, "error": "Selection does not cover a literal pitch token"}).to_string();
    }

    let token = &source[byte_start..byte_end];
    let trimmed = token.trim();
    let Some(Literal::Pitch {
        note,
        accidentals,
        octave: Some(oct),
    }) = Literal::parse_pitch(trimmed)
    else {
        return json!({
            "ok": false,
            "generated": true,
            "error": "This note was generated by an expression rather than a literal pitch token.",
        })
        .to_string();
    };

    let Ok(oct_i8) = i8::try_from(oct) else {
        return json!({"ok": false, "error": "Pitch octave out of range"}).to_string();
    };
    let Ok(pitch) = Pitch::from_note_name(&note, accidentals, oct_i8) else {
        return json!({"ok": false, "error": "Unrecognized pitch token"}).to_string();
    };
    let transposed = pitch.transpose(semitones);
    let replacement = transposed.source();
    let updated = format!(
        "{}{replacement}{}",
        &source[..byte_start],
        &source[byte_end..]
    );
    if let Err(err) = super::entry_statements(&updated) {
        return json!({"ok": false, "error": err.to_string()}).to_string();
    }
    json!({
        "ok": true,
        "source": updated,
        "pitch": replacement,
    })
    .to_string()
}

fn utf16_to_byte(source: &str, target_utf16: usize) -> Option<usize> {
    let mut units = 0usize;
    for (byte_idx, ch) in source.char_indices() {
        if units == target_utf16 {
            return Some(byte_idx);
        }
        units += ch.len_utf16();
        if units > target_utf16 {
            return None;
        }
    }
    (units == target_utf16).then_some(source.len())
}

/// Export a Score to MPE microtonal SMF bytes encoded as base64 inside JSON.
pub fn export_midi_mpe_json(score: &Score) -> String {
    let mut bytes = Vec::new();
    match MidiMpeExporter.export(score, &mut bytes) {
        Ok(()) => json!({"ok": true, "midiBase64": base64_encode(&bytes)}).to_string(),
        Err(err) => json!({"ok": false, "error": err.to_string()}).to_string(),
    }
}

/// Export a Score to a Bitwig Studio / DAWproject archive encoded as base64 inside JSON.
#[cfg(not(target_arch = "wasm32"))]
pub fn export_dawproject_json(score: &Score) -> String {
    match crate::exporter::dawproject::DawprojectExporter::export_bytes(score) {
        Ok(bytes) => json!({"ok": true, "dawprojectBase64": base64_encode(&bytes)}).to_string(),
        Err(err) => json!({"ok": false, "error": err.to_string()}).to_string(),
    }
}

/// Extended pitch-class, Forte set, Z-mate, and Roman numeral details for Studio inspector.
pub fn pitch_class_details_json(
    performance: &Performance,
    score: Option<&Score>,
    track: i32,
    start: f64,
    end: f64,
) -> String {
    let notes: Vec<_> = performance
        .tracks
        .iter()
        .enumerate()
        .filter(|(index, _)| track < 0 || *index == track as usize)
        .flat_map(|(_, tr)| &tr.notes)
        .filter(|note| note.start.to_f64() < end && note.end.to_f64() > start)
        .collect();

    let pcs = PitchClassSet::new(
        notes
            .iter()
            .map(|note| PitchClass::new(note.midi % 12))
            .collect(),
    );
    let classes: Vec<u8> = pcs.classes.iter().map(|pc| pc.0).collect();
    let prime: Vec<u8> = pcs.prime_form().classes.iter().map(|pc| pc.0).collect();
    let ic_vector: Vec<u8> = pcs.interval_class_vector().to_vec();
    let forte_name = if classes.is_empty() {
        None
    } else {
        forte_label_for_pcs(&pcs)
    };
    let z_mate = if classes.is_empty() {
        None
    } else {
        forte_z_mate_for_pcs(&pcs).map(|z| {
            json!({
                "forteName": forte_label_for_pcs(&z),
                "classes": z.classes.iter().map(|pc| pc.0).collect::<Vec<_>>(),
            })
        })
    };

    let mut roman_numerals = Vec::new();
    if let Some(sc) = score {
        if let Ok(analysis) = ScoreAnalysis::from_score(sc) {
            if let Ok(romans) = analysis.roman_numerals(sc) {
                for r in romans {
                    let s = r.range.start.to_f64();
                    let e = r.range.end.to_f64();
                    if s < end && e > start {
                        roman_numerals.push(json!({
                            "movement": r.movement + 1,
                            "start": s,
                            "end": e,
                            "key": r.key,
                            "roman": r.roman,
                            "chordName": r.chord_name,
                        }));
                    }
                }
            }
        }
    }

    json!({
        "noteCount": notes.len(),
        "classes": classes,
        "primeForm": prime,
        "icVector": ic_vector,
        "forteName": forte_name,
        "zMate": z_mate,
        "romanNumerals": roman_numerals,
    })
    .to_string()
}

fn base64_encode(bytes: &[u8]) -> String {
    const TABLE: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut encoded = String::with_capacity(bytes.len().div_ceil(3) * 4);
    for chunk in bytes.chunks(3) {
        let b0 = chunk[0] as usize;
        let b1 = *chunk.get(1).unwrap_or(&0) as usize;
        let b2 = *chunk.get(2).unwrap_or(&0) as usize;
        let bits = (b0 << 16) | (b1 << 8) | b2;
        encoded.push(TABLE[(bits >> 18) & 0x3f] as char);
        encoded.push(TABLE[(bits >> 12) & 0x3f] as char);
        encoded.push(if chunk.len() > 1 {
            TABLE[(bits >> 6) & 0x3f] as char
        } else {
            '='
        });
        encoded.push(if chunk.len() > 2 {
            TABLE[bits & 0x3f] as char
        } else {
            '='
        });
    }
    encoded
}
