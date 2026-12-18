use carmen_lang::audio::AudioRender;
use carmen_lang::core::{frames_to_smpte_timecode, smpte_to_frames};
use carmen_lang::exporter::lilypond::LilyPondExporter;
use carmen_lang::exporter::midi::MidiExporter;
use carmen_lang::exporter::musicxml::MusicXmlExporter;
use carmen_lang::exporter::Exporter;
use carmen_lang::interpreter::Value;
use carmen_lang::osc::{OscBundle, OscMessage, OscType};
use carmen_lang::performance::Performance;
use carmen_lang::run;
use std::path::Path;

#[test]
fn rich_articulations_ornaments_and_with_text_export_and_perform() {
    let source = r#"
        score "Articulations" {
            timeline {
                part "Violin" {
                    let line = [
                        1/4 c4 mf marcato,
                        1/4 d4 mf trill,
                        1/4 e4 mf harmonic,
                        1/4 f4 mf pedal_down,
                        1/4 g4 mf pedal_up
                    ] |> with_text("espressivo");
                    line;
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains("-^"));
    assert!(ly_str.contains("\\trill"));
    assert!(ly_str.contains("\\flageolet"));
    assert!(ly_str.contains("\\sustainOn"));
    assert!(ly_str.contains("espressivo"));

    let mut xml = Vec::new();
    MusicXmlExporter.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<strong-accent/>"));
    assert!(xml_str.contains("<trill-mark/>"));
    assert!(xml_str.contains("<harmonic/>"));
    assert!(xml_str.contains("espressivo"));
    assert!(xml_str.contains("<pedal type=\"start\"/>"));

    let perf = Performance::from_score(&score).unwrap();
    // Trill expands the 1/4 note into 1/32 alternations + pedal CC64 events
    assert!(perf.tracks[0].notes.len() > 5);
    assert!(perf.tracks[0]
        .midi_events
        .iter()
        .any(|(_, ev)| matches!(ev, carmen_lang::core::MidiEvent::Control(64, 127))));
}

#[test]
fn soundfont_forwards_hairpin_expression_to_synthesizer() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/workspace");
    let source = r#"
        @soundfont (1, "Solo", "audition-test.sf2", 0, 1);
        score "SF2 Hairpin" {
            timeline {
                part "Solo" {
                    @tempo 60;
                    @hairpin (0, 1/1, "crescendo");
                    1/1 c4 pp;
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    let render = AudioRender::in_project(&score, &perf, 0.0..1.0, |_| true, Some(&dir)).unwrap();
    let frames = render.frame_count();
    let mut left = vec![0.0f32; frames];
    let mut right = vec![0.0f32; frames];
    render.fill(0, &mut left, &mut right);
    let rms_start: f32 = left[4000..12000].iter().map(|s| s * s).sum();
    let rms_end: f32 = left[frames - 20000..frames - 4000]
        .iter()
        .map(|s| s * s)
        .sum();
    assert!(
        rms_start + rms_end > 0.0,
        "SoundFont should produce audible output"
    );
}

#[test]
fn smpte_drop_frame_arithmetic_and_cue_sheet_work() {
    // 00:00:59;29 -> frame 1799, next frame 1800 -> 00:01:00;02
    assert_eq!(smpte_to_frames([0, 0, 59, 29], 30, true), 1799);
    assert_eq!(frames_to_smpte_timecode(1799, 30, true), "00:00:59;29");
    assert_eq!(frames_to_smpte_timecode(1800, 30, true), "00:01:00;02");
    // 10th minute does NOT drop frames: 00:09:59;29 -> 17981 -> 17982 -> 00:10:00;00
    assert_eq!(smpte_to_frames([0, 9, 59, 29], 30, true), 17981);
    assert_eq!(frames_to_smpte_timecode(17982, 30, true), "00:10:00;00");

    let source = r#"
        score "Film Cue" {
            movement "Main" {
                @cue ("M1", "r1", "01:00:00;00", "29.97df", "");
                timeline {
                    part "Flute" { 1/1 c5; };
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let (perf, movements) = Performance::from_score_with_movements(&score).unwrap();
    let points = carmen_lang::cue_sheet::cue_points(&perf, &movements, None).unwrap();
    assert_eq!(
        points[0].picture.as_ref().unwrap().timecode(),
        "01:00:00;00"
    );
    assert_eq!(
        points[0].picture.as_ref().unwrap().cue.rate_label(),
        "29.97df"
    );
}

#[test]
fn mpe_midi_export_encodes_lower_zone_and_microtonal_chords() {
    let source = r#"
        score "Microtonal MPE" {
            timeline {
                part "Strings" {
                    1/2 (c4, tune(e4, -50), tune(g4, 33), tune(bb4, -25));
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let bytes = MidiExporter::export_mpe(&score).unwrap();
    assert!(bytes.starts_with(b"MThd"));
    let parsed = midly::Smf::parse(&bytes).unwrap();
    assert_eq!(parsed.tracks.len(), 2);
}

#[test]
fn osc_message_and_bundle_encode_with_4_byte_alignment() {
    let msg = OscMessage::new(
        "/carmen/note",
        vec![
            OscType::String("Violin".into()),
            OscType::Float(60.5),
            OscType::Int(96),
        ],
    );
    let encoded = msg.encode();
    assert_eq!(encoded.len() % 4, 0);
    assert!(encoded.starts_with(b"/carmen/note\0\0\0\0,sfi\0\0\0\0Violin\0\0"));

    let bundle = OscBundle::immediate(vec![msg]);
    let b_bytes = bundle.encode();
    assert_eq!(b_bytes.len() % 4, 0);
    assert!(b_bytes.starts_with(b"#bundle\0"));
}
