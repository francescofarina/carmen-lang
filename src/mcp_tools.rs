use crate::analysis::{harmonic_changes, FormChangeKind, ScoreAnalysis};
use crate::audio::Clock;
use crate::common::utils::quote;
use crate::core::{EventContent, Score};
use crate::editor::{passage_trial_source, source_graph};
use crate::exporter::lilypond::LilyPondExporter;
use crate::exporter::midi::{MidiExporter, MidiMpeExporter};
use crate::exporter::musicxml::MusicXmlExporter;
use crate::exporter::text::TextExporter;
use crate::exporter::Exporter;
use crate::interpreter::builtins::{function_categories, search_functions_in_category};
use crate::interpreter::Value as CarmenValue;
use crate::performance::Performance;
use crate::project::ProjectSource;
use serde_json::{json, Value};
use std::path::Path;

pub(super) fn extra_tools() -> [Value; 8] {
    let tool = |name: &str, description: &str, properties: Value, required: &[&str]| {
        json!({
            "name": name,
            "description": description,
            "inputSchema": {"type": "object", "properties": properties, "required": required},
            "annotations": {"readOnlyHint": true, "openWorldHint": false}
        })
    };
    [
        tool(
            "find_functions",
            "Search Carmen functions by name, category, or musical purpose.",
            json!({
                "query": {"type": "string"},
                "category": {"type": "string"}
            }),
            &[],
        ),
        tool(
            "check_score",
            "Evaluate Carmen source or file path (with includes). Reports written whole notes, playback seconds and initial playback tempo in BPM.",
            json!({
                "source": {"type": "string"},
                "path": {"type": "string"}
            }),
            &[],
        ),
        tool(
            "compare_scores",
            "Compare written bar and form changes between two Carmen scores.",
            json!({
                "before": {"type": "string"},
                "after": {"type": "string"},
                "movement": {"type": "string"}
            }),
            &["before", "after"],
        ),
        tool(
            "analyze_score",
            "Run musicological analyses (pitch/rhythm histograms, harmony, Roman numerals, cadences, form, texture) on a score.",
            json!({
                "source": {"type": "string"},
                "path": {"type": "string"}
            }),
            &[],
        ),
        tool(
            "inspect_graph",
            "Return the dependency graph (nodes and edges) for Carmen source bindings.",
            json!({"source": {"type": "string"}}),
            &["source"],
        ),
        tool(
            "render_score",
            "Render a Carmen score to text, lilypond, musicxml, midi (base64), or midi-mpe (base64).",
            json!({
                "source": {"type": "string"},
                "path": {"type": "string"},
                "format": {"type": "string", "enum": ["text", "lilypond", "musicxml", "midi", "midi-mpe"]}
            }),
            &["format"],
        ),
        tool(
            "try_passage",
            "Apply a trial expression to one voice and compare the selected movement (one-based, default 1) on its written bars.",
            json!({
                "source": {"type": "string"},
                "voice": {"type": "string"},
                "first_bar": {"type": "integer"},
                "last_bar": {"type": "integer"},
                "expression": {"type": "string"},
                "movement": {"type": "integer"}
            }),
            &["source", "voice", "first_bar", "last_bar", "expression"],
        ),
        tool(
            "music_theory",
            "Compute scales, chords, Forte set-class names/sets, Z-mates, or 12-tone row forms.",
            json!({
                "operation": {"type": "string", "enum": ["scale", "chord", "forte", "z_mate", "row_form"]},
                "root": {"type": "string"},
                "name": {"type": "string"},
                "quality": {"type": "string"},
                "octaves": {"type": "integer"},
                "inversion": {"type": "integer"},
                "drop": {"type": "integer"},
                "pitches": {"type": "string"},
                "label": {"type": "string"},
                "row": {"type": "string"},
                "form": {"type": "string"},
                "transposition": {"type": "integer"}
            }),
            &["operation"],
        ),
    ]
}

pub(super) fn dispatch(name: &str, args: &Value) -> Option<Result<Value, String>> {
    Some(match name {
        "find_functions" => find_functions(args),
        "check_score" => check_score(args),
        "compare_scores" => compare_scores(args),
        "analyze_score" => analyze_score(args),
        "inspect_graph" => inspect_graph(args),
        "render_score" => render_score(args),
        "try_passage" => try_passage(args),
        "music_theory" => music_theory(args),
        _ => return None,
    })
}

fn find_functions(args: &Value) -> Result<Value, String> {
    let query = args["query"].as_str().unwrap_or("");
    let category = args["category"].as_str();
    let functions: Vec<_> = search_functions_in_category(query, category)
        .into_iter()
        .map(|help| {
            json!({
                "name": help.name,
                "signature": help.signature(),
                "category": help.category,
                "summary": help.summary,
                "example": help.example,
            })
        })
        .collect();
    Ok(json!({
        "categories": function_categories(),
        "functions": functions,
    }))
}

fn load_score(args: &Value) -> Result<(Score, String), String> {
    if let Some(src) = args["source"].as_str() {
        let s = super::score(src)?;
        return Ok((s, src.to_string()));
    }
    if let Some(path) = args["path"].as_str() {
        let project = ProjectSource::load(Path::new(path)).map_err(|err| err.error.to_string())?;
        let s = super::score(&project.source)?;
        return Ok((s, project.source));
    }
    Err("Expected a 'source' or 'path' string argument".into())
}

fn check_score(args: &Value) -> Result<Value, String> {
    let (score, _) = load_score(args)?;
    let (performance, movements) =
        Performance::delivery_with_movements(&score).map_err(|e| e.to_string())?;
    let analysis = ScoreAnalysis::from_score(&score).map_err(|e| e.to_string())?;
    let parts: Vec<_> = analysis
        .voices
        .iter()
        .map(|v| v.address.name.clone())
        .collect();
    let seconds = Clock::new(&performance).seconds(performance.length.to_f64());
    let micros = performance
        .tempos
        .first_key_value()
        .map_or(500_000.0, |(_, &us)| f64::from(us));
    let bpm = 60_000_000.0 / micros;
    // Preserve integer BPM when rounding to MIDI microseconds accounts for the difference.
    let initial_tempo = if (60_000_000.0 / bpm.round()).round() == micros {
        json!(bpm.round() as u32)
    } else {
        json!(bpm)
    };
    let initial_meter = performance
        .meters
        .values()
        .next()
        .copied()
        .map(|(n, d)| format!("{n}/{d}"))
        .unwrap_or_else(|| "4/4".to_string());
    Ok(json!({
        "valid": true,
        "wholeNotes": score.total_duration().to_string(),
        "seconds": seconds,
        "tempo": initial_tempo,
        "meter": initial_meter,
        "movements": movements.iter().map(|m| &m.name).collect::<Vec<_>>(),
        "tracks": performance.tracks.iter().map(|t| &t.name).collect::<Vec<_>>(),
        "parts": parts,
        "sections": analysis.form_sections().len(),
    }))
}

fn compare_scores(args: &Value) -> Result<Value, String> {
    let before_src = args["before"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'before'".to_string())?;
    let after_src = args["after"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'after'".to_string())?;
    let before = super::score(before_src).map_err(|e| format!("Before: {e}"))?;
    let after = super::score(after_src).map_err(|e| format!("After: {e}"))?;
    let mut out = super::compare(&before, &after, args["movement"].as_str())?;
    if let (Ok(ba), Ok(aa)) = (
        ScoreAnalysis::from_score(&before),
        ScoreAnalysis::from_score(&after),
    ) {
        let form_changes: Vec<_> = ba
            .changed_form(&aa)
            .into_iter()
            .map(|c| {
                let kind = match c.kind {
                    FormChangeKind::Added => "added",
                    FormChangeKind::Removed => "removed",
                    FormChangeKind::Ambiguous => "ambiguous",
                    FormChangeKind::Edited { position, music } => {
                        if position && music {
                            "edited_position_and_music"
                        } else if position {
                            "edited_position"
                        } else {
                            "edited_music"
                        }
                    }
                };
                json!({
                    "movement": c.movement,
                    "section": c.section,
                    "kind": kind,
                })
            })
            .collect();
        out["formChanges"] = Value::Array(form_changes);
    }
    Ok(out)
}

fn analyze_score(args: &Value) -> Result<Value, String> {
    let (score_obj, expanded_source) = load_score(args)?;
    let script = format!(
        "{expanded_source}\nlet __s = {expr};\n[pitch_histogram(__s), rhythm_histogram(__s), harmonic_changes(__s), roman_numerals(__s), tonal_cadences(__s), form_sections(__s), texture_profile(__s)];\n",
        expr = extract_final_expression(&expanded_source)?
    );
    let results = match crate::run(&script) {
        Ok(CarmenValue::List(items)) if items.len() == 7 => items,
        _ => return run_analyses_on_score_value(&score_obj),
    };
    Ok(json!({
        "pitchHistogram": carmen_value_to_json(&results[0]),
        "rhythmHistogram": carmen_value_to_json(&results[1]),
        "harmonicChanges": carmen_value_to_json(&results[2]),
        "romanNumerals": carmen_value_to_json(&results[3]),
        "tonalCadences": carmen_value_to_json(&results[4]),
        "formSections": carmen_value_to_json(&results[5]),
        "textureProfile": carmen_value_to_json(&results[6]),
    }))
}

fn extract_final_expression(source: &str) -> Result<String, String> {
    let program = crate::parse(source).map_err(|e| e.to_string())?;
    let Some(last) = program.statements.last() else {
        return Err("Source is empty".into());
    };
    let start = byte_at_pos(source, last.span.start.offset);
    let end = byte_at_pos(source, last.span.end.offset);
    let slice = source[start..end].trim().trim_end_matches(';');
    Ok(slice.to_string())
}

fn byte_at_pos(source: &str, char_offset: usize) -> usize {
    source
        .char_indices()
        .nth(char_offset)
        .map_or(source.len(), |(idx, _)| idx)
}

fn run_analyses_on_score_value(score_obj: &Score) -> Result<Value, String> {
    let analysis = ScoreAnalysis::from_score(score_obj).map_err(|e| e.to_string())?;
    let perf = Performance::from_score(score_obj).map_err(|e| e.to_string())?;
    Ok(json!({
        "harmonicChanges": harmonic_changes(&perf).into_iter().map(|(time, pcs)| json!({
            "time": time.to_string(),
            "centsClasses": pcs,
        })).collect::<Vec<_>>(),
        "romanNumerals": analysis.roman_numerals(score_obj).map_err(|e| e.to_string())?.into_iter().map(|r| json!({
            "movement": r.movement,
            "start": r.range.start.to_string(),
            "end": r.range.end.to_string(),
            "key": r.key,
            "roman": r.roman,
            "chordName": r.chord_name,
            "pitchClasses": r.pitch_classes,
        })).collect::<Vec<_>>(),
        "tonalCadences": analysis.tonal_cadences(score_obj).map_err(|e| e.to_string())?.into_iter().map(|c| json!({
            "movement": c.movement,
            "start": c.range.start.to_string(),
            "end": c.range.end.to_string(),
            "arrival": c.arrival.to_string(),
            "kind": format!("{:?}", c.kind),
            "key": c.key,
        })).collect::<Vec<_>>(),
        "formSections": analysis.form_sections().iter().map(|s| json!({
            "movement": s.movement,
            "name": s.name,
            "label": s.label,
            "start": s.span.start.to_string(),
            "end": s.span.end.to_string(),
        })).collect::<Vec<_>>(),
        "textureProfile": analysis.texture_sections().into_iter().map(|t| json!({
            "movement": t.movement,
            "name": t.name,
            "rehearsal": t.rehearsal,
            "peakVoices": t.peak_voices,
        })).collect::<Vec<_>>(),
    }))
}

fn inspect_graph(args: &Value) -> Result<Value, String> {
    let source = args["source"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'source'".to_string())?;
    let nodes = source_graph(source).map_err(|e| e.to_string())?;
    Ok(json!({ "nodes": nodes }))
}

fn render_score(args: &Value) -> Result<Value, String> {
    let format = args["format"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'format'".to_string())?;
    let (score, _) = load_score(args)?;
    let mut bytes = Vec::new();
    match format {
        "text" => TextExporter::new()
            .export(&score, &mut bytes)
            .map_err(|e| e.to_string())?,
        "lilypond" => LilyPondExporter {}
            .export(&score, &mut bytes)
            .map_err(|e| e.to_string())?,
        "musicxml" => MusicXmlExporter
            .export(&score, &mut bytes)
            .map_err(|e| e.to_string())?,
        "midi" => {
            MidiExporter
                .export(&score, &mut bytes)
                .map_err(|e| e.to_string())?;
            return Ok(json!({
                "format": "midi",
                "encoding": "base64",
                "content": base64_encode(&bytes),
            }));
        }
        "midi-mpe" => {
            MidiMpeExporter
                .export(&score, &mut bytes)
                .map_err(|e| e.to_string())?;
            return Ok(json!({
                "format": "midi-mpe",
                "encoding": "base64",
                "content": base64_encode(&bytes),
            }));
        }
        other => {
            return Err(format!(
                "Unsupported render format '{other}'. Expected text, lilypond, musicxml, midi, or midi-mpe"
            ))
        }
    }
    let text = String::from_utf8(bytes).map_err(|e| e.to_string())?;
    Ok(json!({
        "format": format,
        "encoding": "utf-8",
        "content": text,
    }))
}

fn try_passage(args: &Value) -> Result<Value, String> {
    let source = args["source"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'source'".to_string())?;
    let voice = args["voice"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'voice'".to_string())?;
    let number = |name: &str| {
        args[name]
            .as_u64()
            .and_then(|n| usize::try_from(n).ok())
            .filter(|&n| n > 0)
            .ok_or_else(|| format!("Expected a positive integer argument named '{name}'"))
    };
    let first = number("first_bar")?;
    let last = number("last_bar")?;
    let expression = args["expression"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'expression'".to_string())?;
    let movement = if args["movement"].is_null() {
        1
    } else {
        number("movement")?
    };

    let select = |source: &str, label: &str| {
        let score = super::score(source).map_err(|e| format!("{label}: {e}"))?;
        if !score.is_multi_movement() && movement == 1 {
            return Ok(score);
        }
        score
            .movement_score(movement)
            .ok_or_else(|| format!("No movement {movement}"))
    };
    let before = select(source, "Before")?;
    let revised_source = passage_trial_source(source, voice, movement, first, last, expression)
        .map_err(|e| e.to_string())?;
    let after = select(&revised_source, "Trial")?;
    let comparison = super::compare(&before, &after, None)?;
    Ok(json!({
        "valid": true,
        "source": revised_source,
        "comparison": comparison,
    }))
}

fn music_theory(args: &Value) -> Result<Value, String> {
    let op = args["operation"]
        .as_str()
        .ok_or_else(|| "Expected a string argument named 'operation'".to_string())?;
    let script = match op {
        "scale" => {
            let root = args["root"].as_str().unwrap_or("c4");
            let name = args["name"].as_str().unwrap_or("major");
            let octaves = args["octaves"].as_u64().unwrap_or(1);
            format!("scale({root}, {}, {octaves});", quote(name))
        }
        "chord" => {
            let root = args["root"].as_str().unwrap_or("c4");
            let quality = args["quality"].as_str().unwrap_or("major");
            let inversion = args["inversion"].as_i64().unwrap_or(0);
            let drop = args["drop"].as_i64().unwrap_or(0);
            format!("chord({root}, {}, {inversion}, {drop});", quote(quality))
        }
        "forte" => {
            if let Some(label) = args["label"].as_str() {
                format!(
                    "let s = forte_set({l}); [forte_name(s), s, z_mate(s), interval_class_vector(s)];",
                    l = quote(label)
                )
            } else {
                let pitches = args["pitches"].as_str().unwrap_or("{c4, e4, g4}");
                format!(
                    "let s = {pitches}; [forte_name(s), prime_form(s), z_mate(s), interval_class_vector(s)];"
                )
            }
        }
        "z_mate" => {
            let pitches = args["pitches"].as_str().unwrap_or("{0, 1, 4, 6}");
            format!("let z = z_mate({pitches}); [z, if (z != nil) {{ forte_name(z); }} else {{ nil; }}];")
        }
        "row_form" => {
            let row = args["row"]
                .as_str()
                .unwrap_or("[0, 1, 4, 2, 9, 5, 11, 3, 8, 10, 7, 6]");
            let form = args["form"].as_str().unwrap_or("P");
            let transposition = args["transposition"].as_i64().unwrap_or(0);
            format!("row_form({row}, {}, {transposition});", quote(form))
        }
        other => {
            return Err(format!(
                "Unsupported music_theory operation '{other}'. Expected scale, chord, forte, z_mate, or row_form"
            ))
        }
    };
    let val = crate::run(&script).map_err(|e| e.to_string())?;
    Ok(json!({
        "operation": op,
        "result": carmen_value_to_json(&val),
        "display": val.to_string(),
    }))
}

pub(crate) fn carmen_value_to_json(val: &CarmenValue) -> Value {
    match val {
        CarmenValue::Number(n) => json!(n),
        CarmenValue::String(s) => json!(s),
        CarmenValue::Boolean(b) => json!(b),
        CarmenValue::Pitch(p) => json!(p.source()),
        CarmenValue::PitchClass(pc) => json!(pc.written_note_name()),
        CarmenValue::PitchClassSet(pcs) => {
            Value::Array(pcs.classes.iter().map(|pc| json!(pc.0)).collect())
        }
        CarmenValue::Duration(d) => json!(d.to_fractional_string()),
        CarmenValue::Dynamic(_d) => json!(val.to_string()),
        CarmenValue::Attribute(a) => json!(format!("{a:?}")),
        CarmenValue::Chord(c) => {
            Value::Array(c.pitches.iter().map(|p| json!(p.source())).collect())
        }
        CarmenValue::Rest => json!("~"),
        CarmenValue::List(items) | CarmenValue::Tuple(items) | CarmenValue::Set(items) => {
            Value::Array(items.iter().map(carmen_value_to_json).collect())
        }
        CarmenValue::MusicalEvent(ev) => {
            let content = match &ev.content {
                EventContent::Note(p) => json!(p.source()),
                EventContent::Chord(c) => {
                    Value::Array(c.pitches.iter().map(|p| json!(p.source())).collect())
                }
                EventContent::Rest => json!("~"),
                EventContent::Sequence(seq) => Value::Array(
                    seq.iter()
                        .map(|s| carmen_value_to_json(&CarmenValue::MusicalEvent(s.clone())))
                        .collect(),
                ),
            };
            json!({
                "duration": ev.duration.to_fractional_string(),
                "content": content,
                "dynamic": ev.dynamic.as_ref().map(|d| CarmenValue::Dynamic(*d).to_string()),
            })
        }
        CarmenValue::Nil => Value::Null,
        other => json!(other.to_string()),
    }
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
