#![cfg(not(target_arch = "wasm32"))]

use carmen_lang::core::{MetadataValue, Score};
use carmen_lang::exporter::{lilypond::LilyPondExporter, musicxml::MusicXmlExporter, Exporter};
use carmen_lang::interpreter::Value;
use carmen_lang::musicxml_import::import_musicxml;
use carmen_lang::performance::Performance;
use carmen_lang::run;
use roxmltree::Document;

const TERMINAL: &str = r#"score { @time_signature 4/4; timeline { part "Solo" {
    (1/1 d4) |> crescendo("p", "mf");
}; }; };"#;

fn score(source: &str) -> Score {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("expected a score")
    };
    score
}

fn export(score: &Score, exporter: &dyn Exporter) -> String {
    let mut bytes = Vec::new();
    exporter.export(score, &mut bytes).unwrap();
    String::from_utf8(bytes).unwrap()
}

fn check_round_trip(original: &Score, count: usize) -> String {
    let xml = export(original, &MusicXmlExporter);
    let imported = import_musicxml(&xml).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let result = score(&imported.source);
    let targets = result
        .timelines()
        .flat_map(|(t, _)| &t.parts)
        .flat_map(|part| {
            part.context_changes
                .iter()
                .chain(part.staves.iter().flat_map(|s| &s.context_changes))
        })
        .filter(|change| matches!(change.value, MetadataValue::TargetHairpin(_)));
    assert_eq!(targets.count(), count, "{}", imported.source);
    let before = Performance::for_delivery(original).unwrap();
    let after = Performance::for_delivery(&result).unwrap();
    assert_eq!(before.length, after.length);
    assert_eq!(before.tracks.len(), after.tracks.len());
    for (left, right) in before.tracks.iter().zip(after.tracks) {
        assert_eq!(left.notes.len(), right.notes.len());
        for (a, b) in left.notes.iter().zip(right.notes) {
            assert_eq!(
                (a.start, a.end, a.sounding_end),
                (b.start, b.end, b.sounding_end)
            );
            assert_eq!((a.midi, a.velocity), (b.midi, b.velocity));
            assert_eq!(a.expression_points(), b.expression_points());
        }
    }
    xml
}

#[test]
fn terminal_arrival_has_a_visible_level_and_no_extra_time() {
    let written = score(TERMINAL);
    let xml = check_round_trip(&written, 1);
    assert_eq!(xml.matches("<note>").count(), 1);
    assert_eq!(xml.matches("<mf/>").count(), 1);
    assert!(!xml.contains("other-direction"));
    let doc = Document::parse(&xml).unwrap();
    let arrival = doc
        .descendants()
        .find(|n| n.has_tag_name("mf"))
        .unwrap()
        .ancestors()
        .find(|n| n.has_tag_name("direction"))
        .unwrap();
    assert!(arrival
        .descendants()
        .any(|n| n.has_tag_name("wedge") && n.attribute("type") == Some("stop")));
    let value = |name: &str| arrival.children().find(|n| n.has_tag_name(name))?.text();
    assert_eq!(value("offset"), Some("4"));
    assert_eq!(value("voice"), Some("1"));
    let ly = export(&written, &LilyPondExporter {});
    assert_eq!(ly.matches(r#"carmen-arrival "mf""#).count(), 1);
    assert_eq!(ly.matches(r"s1*0\!").count(), 1);
}

#[test]
fn reset_attacks_and_shared_turns_preserve_both_written_and_sounding_levels() {
    for next in ["1/4 e4 pp", "1/4 e4 sfz", "1/4 e4 mf", "1/4 ~"] {
        let original =
            score(&TERMINAL.replace("}; }; };", &format!("{next}; 1/4 a4; }}; }}; }};")));
        let xml = check_round_trip(&original, 1);
        assert_eq!(xml.matches("<mf/>").count(), 1, "{next}");
        let reset = next.ends_with("pp") || next.ends_with("sfz");
        let doc = Document::parse(&xml).unwrap();
        let stop = doc
            .descendants()
            .find(|n| n.attribute("type") == Some("stop"))
            .unwrap()
            .ancestors()
            .find(|n| n.has_tag_name("direction"))
            .unwrap();
        assert_eq!(stop.children().any(|n| n.has_tag_name("sound")), !reset);
        let ly = export(&original, &LilyPondExporter {});
        assert_eq!(
            ly.matches(r"\mf").count() + ly.matches(r#"carmen-arrival "mf""#).count(),
            1
        );
        if reset {
            assert!(xml.contains(&format!("<{}/>", next.split_whitespace().last().unwrap())));
        }
    }
    let wave = score(
        r#"let rise = (1/4 d5) |> crescendo("p", "mf");
        score { timeline { part { rise; rise; (1/2 a5) |> diminuendo("mf", "pp"); }; }; };"#,
    );
    let xml = check_round_trip(&wave, 3);
    assert_eq!(xml.matches("<mf/>").count(), 2);
    assert_eq!(xml.matches("<p/>").count(), 2);
    assert_eq!(xml.matches("<pp/>").count(), 1);
    assert_eq!(xml.matches("<wedge type=\"stop\"").count(), 3);
    assert_eq!(xml.matches("<sound dynamics=").count(), 4);
}

#[test]
fn tide_lines_prints_cutoff_without_changing_the_imported_dynamics() {
    let source = include_str!("../examples/tide-lines.carmen");
    let notes = score(&source.replace("notation = \"technical\"", "notation = \"off\""));
    let plain = check_round_trip(&notes, 2);
    assert!(!plain.contains("carmen:timbre"));
    let printed = export(&score(source), &MusicXmlExporter);
    assert!(printed.contains("carmen:timbre"));
    assert!(printed.contains("450 Hz") && printed.contains("3600 Hz"));
    let imported = import_musicxml(&printed).unwrap();
    assert_eq!(imported.source, import_musicxml(&plain).unwrap().source);
    for warning in &imported.warnings {
        assert!(
            warning.starts_with("Unsupported direction <other-direction>")
                || warning.starts_with("Unsupported direction <words>"),
            "{warning}"
        );
    }
}

#[test]
fn one_voices_ending_does_not_rewrite_the_other_voice() {
    let duet = score(
        r#"let fall = [1/4 ~, 1/2 d3] |> diminuendo("mf", "pp");
        score { timeline { part "Keys" {
            @offset 1/4;
            staff 1 { 2/1 g5; };
            staff 2 { (1/4 [d4, f, a, g] p, fall); };
        }; }; };"#,
    );
    let xml = check_round_trip(&duet, 1);
    let doc = Document::parse(&xml).unwrap();
    let mut count = 0;
    for node in doc.descendants().filter(|n| n.has_tag_name("wedge")) {
        let dir = node
            .ancestors()
            .find(|n| n.has_tag_name("direction"))
            .unwrap();
        assert_eq!(dir.attribute("placement"), Some("below"));
        assert!(dir
            .children()
            .any(|n| n.has_tag_name("voice") && n.text() == Some("3")));
        assert!(dir
            .children()
            .any(|n| n.has_tag_name("staff") && n.text() == Some("2")));
        count += 1;
    }
    assert_eq!(count, 2);
    let ly = export(&duet, &LilyPondExporter {});
    assert!(ly.contains(r"\dynamicDown"));
    assert!(!ly.contains(r"\dynamicUp"));
    assert_eq!(ly.matches(r#"carmen-arrival "pp""#).count(), 1);
}

#[test]
fn unrelated_dynamic_directions_are_never_inferred_as_named_targets() {
    let relative = score(
        r#"score { timeline { part {
        (1/1 d4 p) |> hairpin("crescendo"); 1/4 e4 mf;
    }; }; };"#,
    );
    let old = check_round_trip(&relative, 0);
    assert!(import_musicxml(&old).unwrap().source.contains("@hairpin"));
    let named = export(&score(TERMINAL), &MusicXmlExporter);
    for (input, reason) in [
        (named.replace("<mf/>", "<pp/>"), "contradictory"),
        (named.replace("<mf/>", "<sfz/>"), "ambiguous"),
        (
            named.replace(
                "<direction-type><dynamics><p/></dynamics></direction-type>",
                "",
            ),
            "incomplete",
        ),
        (named.replace("<mf/>", "<p/><mf/>"), "ambiguous"),
        (
            named.replace(
                "<pitch><step>D</step><alter>0</alter><octave>4</octave></pitch>",
                "<rest/>",
            ),
            "sounding",
        ),
        (
            named.replace(
                "<notations></notations>",
                "<notations><articulations><accent/></articulations></notations>",
            ),
            "articulation",
        ),
    ] {
        let imported = import_musicxml(&input).unwrap();
        assert!(
            imported.warnings.iter().any(|w| w.contains(reason)),
            "expected {reason}: {:?}",
            imported.warnings
        );
        assert!(!imported.source.contains("crescendo") && !imported.source.contains("hairpin"));
    }
}

#[test]
fn seeded_voice_target_round_trips_keep_bar_splits_rests_and_repeats() {
    let mut seed = 0x9347_a519_u32;
    for _ in 0..40 {
        seed = seed.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        let first = 1 + seed % 6;
        let gap = 1 + (seed >> 8) % 5;
        let last = 16 - first - gap;
        let text = if seed & 0x10000 == 0 {
            r#"crescendo("pp", "f")"#
        } else {
            r#"diminuendo("mf", "p")"#
        };
        let mut lanes = ["named", "1/1 a3 mp"];
        if seed & 0x20000 != 0 {
            lanes.swap(0, 1);
        }
        let source = format!(
            r#"
            let named = [{first}/16 d5, {gap}/16 ~, {last}/16 (f5, a)] |> {text};
            score {{ @time_signature 4/4; timeline {{
                @repeat (0, 2, 2);
                part {{ staff 1 {{
                    1/4 ~; ({}, {}); (3/4 e5, 3/4 g3);
                }}; }};
            }}; }};"#,
            lanes[0], lanes[1]
        );
        check_round_trip(&score(&source), 1);
    }
}

#[test]
#[ignore = "requires LilyPond with SVG support"]
fn lilypond_draws_terminal_glyphs_and_plays_exactly_one_whole_note() {
    use midly::{MidiMessage, Smf, Timing, TrackEventKind};
    use std::process::Command;
    let dir = std::env::temp_dir().join(format!("carmen-terminal-wedge-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let lily = export(&score(TERMINAL), &LilyPondExporter {});
    std::fs::write(dir.join("solo.ly"), lily).unwrap();
    let output = Command::new("lilypond")
        .current_dir(&dir)
        .args(["--svg", "-dwarning-as-error", "solo.ly"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let svg = std::fs::read_to_string(dir.join("solo.svg")).unwrap();
    let midi = std::fs::read(dir.join("solo.midi")).unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    let doc = Document::parse(&svg).unwrap();
    assert!(
        doc.descendants()
            .filter(|n| n.has_tag_name("a"))
            .any(|group| {
                group
                    .descendants()
                    .filter(|n| n.has_tag_name("line"))
                    .count()
                    == 2
                    && group
                        .descendants()
                        .filter(|n| n.has_tag_name("path"))
                        .count()
                        == 2
            }),
        "expected one hairpin with the two glyphs of mf"
    );
    let parsed = Smf::parse(&midi).unwrap();
    let Timing::Metrical(ppq) = parsed.header.timing else {
        panic!("expected metrical MIDI")
    };
    let mut attacks = Vec::new();
    let mut end = 0;
    for track in parsed.tracks {
        let mut at = 0;
        for event in track {
            at += event.delta.as_int();
            if let TrackEventKind::Midi {
                message: MidiMessage::NoteOn { key, vel },
                ..
            } = event.kind
            {
                if vel.as_int() != 0 {
                    attacks.push((at, key.as_int()));
                }
            }
        }
        end = end.max(at);
    }
    assert_eq!(attacks, [(0, 62)]);
    assert_eq!(end, u32::from(ppq.as_int()) * 4);
}
