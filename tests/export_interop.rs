#![cfg(not(target_arch = "wasm32"))]

use carmen_lang::core::{MetadataValue, Score};
use carmen_lang::exporter::{
    dawproject::DawprojectExporter,
    lilypond::LilyPondExporter,
    midi::{MidiExporter, MidiMpeExporter},
    musicxml::MusicXmlExporter,
    DeliveryReport, ExportFormat, Exporter,
};
use carmen_lang::interpreter::Value;
use carmen_lang::musicxml_import::import_musicxml;
use carmen_lang::performance::Performance;
use carmen_lang::run;
use midly::{MidiMessage, Smf, TrackEventKind};
use roxmltree::Document;
use std::io::{Cursor, Read};

fn score(source: &str) -> Score {
    let Value::Score(score) = run(source).unwrap() else {
        panic!("expected a score");
    };
    score
}

fn export(score: &Score, exporter: &dyn Exporter) -> Vec<u8> {
    let mut bytes = Vec::new();
    exporter.export(score, &mut bytes).unwrap();
    bytes
}

fn xml(score: &Score) -> String {
    String::from_utf8(export(score, &MusicXmlExporter)).unwrap()
}

fn round_trip(original: &Score) -> Score {
    let imported = import_musicxml(&xml(original)).unwrap();
    assert!(imported.warnings.is_empty(), "{:?}", imported.warnings);
    let result = score(&imported.source);
    let before = Performance::for_delivery(original).unwrap();
    let after = Performance::for_delivery(&result).unwrap();
    assert_eq!(before.length, after.length);
    assert_eq!(before.tracks.len(), after.tracks.len());
    for (a, b) in before.tracks.iter().zip(&after.tracks) {
        assert_eq!(a.notes.len(), b.notes.len());
        for (x, y) in a.notes.iter().zip(&b.notes) {
            assert_eq!(
                (x.start, x.end, x.sounding_end),
                (y.start, y.end, y.sounding_end)
            );
            assert_eq!((x.midi, x.velocity), (y.midi, y.velocity));
            assert_eq!(x.expression_points(), y.expression_points());
        }
    }
    result
}

#[test]
fn satie_preserves_all_ten_melody_wedges_and_tied_notes() {
    let original = score(include_str!("../examples/satie-gymnopedie-1.carmen"));
    let imported = round_trip(&original);
    let staff = &imported.timeline.unwrap().parts[0].staves[0];
    let melody_pins = staff
        .context_changes
        .iter()
        .filter(|change| matches!(change.value, MetadataValue::VoiceHairpin { voice: 0, .. }));
    assert_eq!(melody_pins.count(), 10);
}

#[test]
fn directions_share_the_notes_part_wide_voice_ids_and_exact_offsets() {
    let original = score(
        r#"
        let high = 1/2 [d5, f] p;
        let low = 1/2 [d3, f] mp;
        score { timeline { part "Piano" {
            @offset 1/4;
            staff 1 { 3/1 a5; };
            staff 2 {
                @hairpin (2, 3, "crescendo");
                (high |> hairpin("crescendo"), low);
                (high, low |> hairpin("diminuendo"));
                (high, low);
            };
        }; }; };
        "#,
    );
    let text = xml(&original);
    let doc = Document::parse(&text).unwrap();
    let ids: Vec<_> = doc
        .descendants()
        .filter(|n| n.has_tag_name("wedge"))
        .map(|w| {
            let dir = w.parent().unwrap().parent().unwrap();
            let child = |name: &str| dir.children().find(|n| n.has_tag_name(name))?.text();
            assert_eq!(child("staff"), Some("2"));
            assert_eq!(child("offset"), Some("1"));
            (w.attribute("type").unwrap(), child("voice"))
        })
        .collect();
    assert_eq!(
        ids,
        [
            ("crescendo", Some("2")),
            ("stop", Some("2")),
            ("diminuendo", Some("3")),
            ("stop", Some("3")),
            ("crescendo", None),
            ("stop", None),
        ]
    );
    let ly = String::from_utf8(export(&original, &LilyPondExporter {})).unwrap();
    assert!(ly.contains(r"\dynamicUp s1*1/4 s1*1/1\< s1*0\!"));
    assert!(ly.contains(r"\dynamicDown s1*5/4 s1*1/1\> s1*0\!"));
    assert_eq!(ly.matches(r"s1*0\<").count(), 1);
    round_trip(&original);
}

#[test]
fn a_voice_wedge_does_not_restate_the_siblings_written_dynamic() {
    let source = r#"score { timeline { part {
            @offset 1/3;
            staff 1 {
                (hairpin(1/2 d5 p, "crescendo"), 1/2 d3 mp);
                (1/2 e5 p, 1/2 e3 mp);
            };
        }; }; };"#;
    for offset in ["1/3", "duration(1, 256)"] {
        let original = score(&source.replace("1/3", offset));
        let text = xml(&original);
        assert_eq!(text.matches("<p/>").count(), 2);
        assert_eq!(text.matches("<mp/>").count(), 1);
        round_trip(&original);
    }
}

#[test]
fn seeded_scopes_survive_rests_bar_splits_and_a_sustained_sibling() {
    let mut state = 0x510e_527f_u32;
    for _ in 0..48 {
        state = state.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
        let first = state % 6 + 1;
        let last = first + 1 + (state >> 8) % (8 - first);
        let kind = if state & 0x10000 == 0 {
            "crescendo"
        } else {
            "diminuendo"
        };
        let lane = format!(
            r#"[{first}/8 ~, hairpin([1/8 d5 p, {}], "{kind}"), {}]"#,
            if last > first + 1 {
                format!("{}/8 f5", last - first - 1)
            } else {
                "[]".into()
            },
            if last < 8 {
                format!("{}/8 ~", 8 - last)
            } else {
                "[]".into()
            }
        );
        let mut pair = [lane, "1/1 g3 mp".into()];
        if state & 0x20000 != 0 {
            pair.swap(0, 1);
        }
        let offset = (state >> 24) % 4 + 1;
        let source = format!(
            "score {{ timeline {{ part {{ @offset {offset}/8; ({}, {}); }}; }}; }};",
            pair[0], pair[1]
        );
        round_trip(&score(&source));
    }
}

#[test]
fn import_diagnoses_unsafe_voice_targets_instead_of_widening_them() {
    let original =
        score(r#"score { timeline { part { (hairpin(1/1 d5, "crescendo"), 1/1 d3); }; }; };"#);
    let text = xml(&original);
    let select = "<offset>0</offset><voice>1</voice>";
    for (broken, reason) in [
        (
            text.replacen(select, "<offset>0</offset><voice>2</voice>", 1),
            "conflicting voice",
        ),
        (
            text.replace("<voice>1</voice><staff>", "<voice>9</voice><staff>"),
            "missing voice",
        ),
        (
            text.replacen(select, "<offset>1</offset><voice>1</voice>", 1),
            "held note",
        ),
    ] {
        let imported = import_musicxml(&broken).unwrap();
        assert!(
            imported.warnings.iter().any(|w| w.contains(reason)),
            "{:?}",
            imported.warnings
        );
        assert!(!imported.source.contains("hairpin"));
        assert_eq!(
            DeliveryReport::for_score(&score(&imported.source))
                .unwrap()
                .held_note_curves,
            0
        );
    }
    let inferred = text.replacen(select, "<offset>0</offset>", 1);
    let imported = import_musicxml(&inferred).unwrap();
    assert!(imported.warnings.is_empty());
    assert!(imported.source.contains("hairpin([1/1 d5]"));
    let ambiguous = text.replacen(select, "<voice>1</voice><voice>2</voice>", 1);
    assert!(import_musicxml(&ambiguous)
        .err()
        .unwrap()
        .contains("hairpin voice"));
}

#[test]
fn import_keeps_a_context_change_and_reports_the_unsplittable_voice_wedge() {
    let original = score(
        r#"score { timeline { part {
            (hairpin(1/2 [d5, f], "crescendo"), 1/2 [d3, f]);
        }; }; };"#,
    );
    let changed = xml(&original).replacen(
        "<note>",
        "<direction><direction-type><rehearsal>B</rehearsal></direction-type><offset>2</offset></direction><note>",
        1,
    );
    let imported = import_musicxml(&changed).unwrap();
    assert!(imported
        .warnings
        .iter()
        .any(|w| w.contains("staff context change") && w.contains("voice 1")));
    assert!(imported.source.contains("@rehearsal \"B\";"));
    assert!(!imported.source.contains("hairpin"));
}

#[test]
fn archived_gain_is_ordered_note_relative_and_independent_of_cc11() {
    let original = score(
        r#"
        score { @time_signature 4/4; timeline {
            @repeat (0, 1, 2);
            part "Duet" { staff 1 {
                (hairpin(1/1 tune(d5, 25) fp, "crescendo"), 1/1 d3);
                (1/1 d5, hairpin(1/1 d3 pppp, "crescendo"));
            }; };
            part "Fine" {
                @hairpin (duration(2500001, 10000000), 1, "diminuendo");
                1/1 e4 sfp;
            };
        }; };
        "#,
    );
    let expected = Performance::for_delivery(&original).unwrap();
    let report = DeliveryReport::from_performance(&expected);
    assert_eq!(report.held_note_curves, 5);
    assert_eq!(report, DeliveryReport::for_score(&original).unwrap());
    assert!(report.warnings(&ExportFormat::Dawproject).is_empty());
    let bytes = DawprojectExporter::export_bytes(&original).unwrap();
    let mut zip = zip::ZipArchive::new(Cursor::new(bytes)).unwrap();
    let mut project = String::new();
    zip.by_name("project.xml")
        .unwrap()
        .read_to_string(&mut project)
        .unwrap();
    let doc = Document::parse(&project).unwrap();
    assert!(!project.contains("channelController"));
    let notes: Vec<_> = doc
        .descendants()
        .filter(|n| n.has_tag_name("Note"))
        .collect();
    let expected: Vec<_> = expected.tracks.iter().flat_map(|t| &t.notes).collect();
    assert_eq!(notes.len(), expected.len());
    for (node, note) in notes.into_iter().zip(expected) {
        let points: Vec<_> = node
            .descendants()
            .filter(|p| p.has_tag_name("Points") && p.attribute("unit") == Some("linear"))
            .flat_map(|p| p.children().filter(|n| n.has_tag_name("RealPoint")))
            .map(|n| {
                let number = |name: &str| n.attribute(name).unwrap().parse::<f64>().unwrap();
                (number("time"), number("value"))
            })
            .collect();
        assert!(points.windows(2).all(|p| p[0].0 < p[1].0));
        assert_eq!(points.len(), note.expression_points().len());
        for ((time, gain), &(at, expected_gain)) in points.into_iter().zip(note.expression_points())
        {
            assert_eq!(time, (at - note.start).to_f64() * 4.0);
            assert!((gain - expected_gain).abs() < 1e-12);
        }
    }
}

#[test]
fn delivery_advice_matches_standard_and_mpe_bytes_without_inventing_controllers() {
    let source = r#"
        score { timeline { part {
            (hairpin(1/1 d5 fp, "crescendo"), 1/1 d3 p);
        }; }; };
    "#;
    for explicit in [false, true] {
        let controls = r#"part { @midi_event (0, "cc", 11, 89); @midi_event (1/2, "cc", 74, 54);"#;
        let original = if explicit {
            score(&source.replace("part {", controls))
        } else {
            score(source)
        };
        let report = DeliveryReport::for_score(&original).unwrap();
        assert_eq!(report.held_note_curves, 1);
        assert_eq!(report.controllers.len(), if explicit { 2 } else { 0 });
        let daw = report.warnings(&ExportFormat::Dawproject);
        assert_eq!(daw.iter().any(|w| w.contains("omits CC 74")), explicit);
        for (route, bytes, expected, advice) in [
            (
                ExportFormat::Midi,
                export(&original, &MidiExporter),
                1,
                "shared by its voices",
            ),
            (
                ExportFormat::MidiMpe,
                export(&original, &MidiMpeExporter),
                2,
                "active member channels",
            ),
        ] {
            let warnings = report.warnings(&route).join(" ");
            assert!(warnings.contains("omits held-note gain on 1 note"));
            assert_eq!(warnings.contains(advice), explicit);
            let parsed = Smf::parse(&bytes).unwrap();
            let mut ccs = Vec::new();
            let mut attacks = Vec::new();
            for event in parsed.tracks.iter().flatten() {
                match event.kind {
                    TrackEventKind::Midi {
                        message: MidiMessage::NoteOn { key, vel },
                        ..
                    } => attacks.push((key.as_int(), vel.as_int())),
                    TrackEventKind::Midi {
                        message: MidiMessage::Controller { controller, value },
                        ..
                    } if matches!(controller.as_int(), 11 | 74) => {
                        ccs.push((controller.as_int(), value.as_int()));
                    }
                    _ => {}
                }
            }
            attacks.sort_unstable();
            assert_eq!(attacks, [(50, 48), (74, 104)]);
            assert_eq!(ccs.len(), if explicit { expected * 2 } else { 0 });
            for expected_cc in [(11, 89), (74, 54)] {
                assert_eq!(
                    ccs.iter().filter(|&&cc| cc == expected_cc).count(),
                    if explicit { expected } else { 0 }
                );
            }
        }
    }
}
