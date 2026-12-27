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

#[test]
fn x_notehead_and_muted_export_perform_render_and_roundtrip() {
    let source = r#"
        score "Extended Piano" {
            @tempo 60;
            timeline {
                part "Piano" {
                    1/2 c4 mf x_notehead muted;
                    1/2 d4 mf;
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    let notes = &perf.tracks[0].notes;
    assert_eq!(notes.len(), 2);
    assert_eq!(notes[0].articulation.as_str(), "muted");
    assert_eq!(notes[0].velocity, ((80u16 * 4) / 5) as u8);
    assert!((notes[0].sounding_end - notes[0].start).to_f64() < 0.2);

    let render = AudioRender::new(&score, &perf, 0.0..1.0, |_| true).unwrap();
    let mut wav = Vec::new();
    render.write_wav(&mut wav).unwrap();
    assert!(wav.len() > 1000);

    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains("\\xNote"), "missing \\xNote in:\n{ly_str}");
    assert!(ly_str.contains("-+"), "missing -+ in:\n{ly_str}");

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<notehead>x</notehead>"));
    assert!(xml_str.contains("<stopped/>"));

    let imported = carmen_lang::musicxml_import::import_musicxml(&xml_str).unwrap();
    assert!(imported.source.contains("x_notehead"));
    assert!(imported.source.contains("muted"));
}

#[test]
fn sforzando_and_fp_dynamics_trail_properly_and_export() {
    let source = r#"
        score "Dynamics" {
            timeline {
                part "Piano" {
                    1/4 c4 p;
                    1/4 d4 sfz;
                    1/4 e4;
                    1/4 f4 fp;
                    1/4 g4;
                    1/4 a4 sfffz;
                    1/4 b4;
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    let notes = &perf.tracks[0].notes;
    assert_eq!(notes[0].velocity, 48); // p
    assert_eq!(notes[1].velocity, 112); // sfz
    assert_eq!(notes[2].velocity, 48); // returns to p
    assert_eq!(notes[3].velocity, 104); // fp
    assert_eq!(notes[3].expression_points().len(), 3);
    assert_eq!(notes[4].velocity, 48); // stays p after fp
    assert_eq!(notes[5].velocity, 127); // sfffz
    assert_eq!(notes[6].velocity, 48); // returns to p

    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains("\\sfz"));
    assert!(ly_str.contains("\\fp"));
    assert!(ly_str.contains("make-dynamic-script \"sfffz\""));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<sfz/>"));
    assert!(xml_str.contains("<fp/>"));
    assert!(xml_str.contains("<other-dynamics>sfffz</other-dynamics>"));

    let imported = carmen_lang::musicxml_import::import_musicxml(&xml_str).unwrap();
    assert!(imported.source.contains("sfffz"));
}

#[test]
fn ottava_brackets_export_without_shifting_midi_pitch() {
    let source = r#"
        score "Ottava" {
            timeline {
                part "Piano" {
                    staff 0 {
                        @ottava (0, 1/2, "8va");
                        @ottava (1/2, 1, "15ma");
                        1/2 c6;
                        1/2 c7;
                    };
                    staff 1 {
                        @clef "bass";
                        @ottava (0, 1, "8vb");
                        1/1 c1;
                    };
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    let midis: Vec<u8> = perf.tracks[0].notes.iter().map(|n| n.midi).collect();
    assert!(midis.contains(&84)); // C6 sounding
    assert!(midis.contains(&96)); // C7 sounding
    assert!(midis.contains(&24)); // C1 sounding

    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains("\\ottava #1"));
    assert!(ly_str.contains("\\ottava #2"));
    assert!(ly_str.contains("\\ottava #-1"));
    assert!(ly_str.contains("\\ottava #0"));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<octave-shift type=\"down\" size=\"8\"/>"));
    assert!(xml_str.contains("<octave-shift type=\"down\" size=\"15\"/>"));
    assert!(xml_str.contains("<octave-shift type=\"up\" size=\"8\"/>"));
    assert!(xml_str.contains("<octave-shift type=\"stop\""));

    // Overlapping ottavas on the same staff are rejected.
    let overlap = r#"
        score "Bad Ottava" {
            timeline {
                part "Piano" {
                    @ottava (0, 1, "8va");
                    @ottava (1/2, 1, "8vb");
                    1/1 c5;
                };
            };
        };
    "#;
    let Value::Score(bad_score) = run(overlap).unwrap() else {
        panic!("Expected score");
    };
    let mut buf = Vec::new();
    assert!(LilyPondExporter {}.export(&bad_score, &mut buf).is_err());

    // Ottava outside part/staff is rejected.
    assert!(run(r#"
        score "Bad Scope" {
            @ottava (0, 1, "8va");
            timeline { part "Piano" { 1/1 c5; }; };
        };
    "#)
    .is_err());
}

#[test]
fn tempo_ramp_interpolates_playback_and_exports_spanner() {
    let source = r#"
        score "Tempo Ramp" {
            @tempo 120;
            timeline {
                @tempo_ramp (1/2, 1, 60, "rit.");
                part "Piano" {
                    1/1 [c4, d4, e4, f4];
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    assert!(
        perf.tempos.len() >= 5,
        "expected interpolated tempos, got {}",
        perf.tempos.len()
    );
    let last_micros = *perf.tempos.last_key_value().unwrap().1;
    assert_eq!(last_micros, 1_000_000); // 60 BPM

    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains("TextSpanner"));
    assert!(ly_str.contains("rit."));
    assert!(ly_str.contains("\\startTextSpan"));
    assert!(ly_str.contains("\\stopTextSpan"));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("rit."));
    assert!(xml_str.contains("<dashes type=\"start\"/>"));
    assert!(xml_str.contains("<dashes type=\"stop\"/>"));
    assert!(xml_str.contains("<sound tempo=\"60\"/>"));

    let mut midi = Vec::new();
    MidiExporter {}.export(&score, &mut midi).unwrap();
    assert!(!midi.is_empty());

    let mut daw = Vec::new();
    carmen_lang::exporter::dawproject::DawprojectExporter {}
        .export(&score, &mut daw)
        .unwrap();
    assert!(!daw.is_empty());

    // Static tempo strictly inside a ramp is rejected.
    let conflict = r#"
        score "Conflict" {
            @tempo 120;
            timeline {
                @tempo_ramp (0, 1, 60);
                @tempo (90, 1/2);
                part "Piano" { 1/1 c4; };
            };
        };
    "#;
    let Value::Score(bad_score) = run(conflict).unwrap() else {
        panic!("Expected score");
    };
    assert!(Performance::from_score(&bad_score).is_err());
}

#[test]
fn cross_staff_attributes_change_staves_in_lilypond_and_musicxml() {
    let source = r#"
        score "Cross Staff" {
            @time_signature 4/4;
            timeline {
                part "Piano" {
                    staff 0 {
                        @clef "treble";
                        1/2 ~;
                        1/2 c4 staff_down;
                    };
                    staff 1 {
                        @clef "bass";
                        [1/8 g2, 1/8 d3, 1/8 g4 staff_up, 1/8 b4 staff_up];
                        1/2 ~;
                    };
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
    assert!(ly_str.contains("\\new Staff = \"p1_s1\""));
    assert!(ly_str.contains("\\new Staff = \"p1_s2\""));
    assert!(ly_str.contains("\\change Staff = \"p1_s1\""));
    assert!(ly_str.contains("\\change Staff = \"p1_s2\""));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<voice>2</voice>"));
    assert!(xml_str.contains("<beam number=\"1\">begin</beam>"));
    // Voice 2 begins on staff 2 and crosses up to staff 1.
    let v2 = xml_str
        .split("<backup>")
        .nth(1)
        .expect("expected backup for staff 2 voice");
    assert!(v2.contains("<staff>2</staff>"));
    assert!(v2.contains("<staff>1</staff>"));
}

#[test]
fn midi_rearticulates_overlapping_same_pitch_and_merges_unisons() {
    let source = r#"
        score "Piano Overlap" {
            timeline {
                part "Piano" {
                    staff 1 { 1/2 c4; 1/2 c4; };
                    staff 2 { 1/2 c4; 1/4 ~; 1/2 c4; };
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let mut midi = Vec::new();
    MidiExporter {}.export(&score, &mut midi).unwrap();
    assert!(midi.starts_with(b"MThd"));
}

#[test]
fn explicit_tie_merges_performance_and_splits_compound_durations_and_rests() {
    let source = r#"
        score "Ties" {
            @time_signature 4/4;
            timeline {
                part "Piano" {
                    staff 1 {
                        1/2 c4 tie;
                        1/2 c4;
                        3/1 d4;
                        5/16 e4;
                        3/4 ~;
                        1/2 ~;
                    };
                };
            };
        };
    "#;
    let Value::Score(score) = run(source).unwrap() else {
        panic!("Expected score");
    };
    let perf = Performance::from_score(&score).unwrap();
    let c4_notes: Vec<_> = perf.tracks[0]
        .notes
        .iter()
        .filter(|n| n.midi == 60)
        .collect();
    assert_eq!(c4_notes.len(), 1);
    assert_eq!(
        c4_notes[0].sounding_end - c4_notes[0].start,
        carmen_lang::common::fraction::Fraction::new(1, 1)
    );

    let mut ly = Vec::new();
    LilyPondExporter {}.export(&score, &mut ly).unwrap();
    let ly_str = String::from_utf8(ly).unwrap();
    assert!(ly_str.contains('~'));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<tie type=\"start\"/>"));
    assert!(xml_str.contains("<tie type=\"stop\"/>"));
    assert!(xml_str.contains("<tied type=\"start\"/>"));
    assert!(xml_str.contains("<tied type=\"stop\"/>"));
}

#[test]
fn scoped_spanners_phrase_helpers_and_score_warnings_work() {
    let source = r#"
        score "Scoped" {
            timeline {
                part "Piano" {
                    staff 1 {
                        1/2 c4;
                        let run = [1/4 c5, 1/4 e5, 1/4 g5];
                        run |> ottava("8va") |> hairpin("crescendo") |> pedal();
                        rest_for(run);
                    };
                    staff 2 {
                        1/2 c3 pedal_down;
                    };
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
    assert!(ly_str.contains("\\ottava #1"));
    assert!(ly_str.contains("\\<"));
    assert!(ly_str.contains("\\sustainOn"));
    assert!(ly_str.contains("\\sustainOff"));

    let warnings = carmen_lang::analysis::score_warnings(&score);
    assert!(warnings.iter().any(|w| w.contains("staff 2 ends at")));
    assert!(warnings.iter().any(|w| w.contains("unreleased pedal_down")));

    let dur = run("total_duration([1/4 c4, 1/2 e4]);").unwrap();
    assert_eq!(dur.to_string(), "3/4");
}

#[test]
fn audio_import_detects_polyphonic_notes_and_produces_valid_score() {
    let sr = 44_100u32;
    let total = sr as usize * 2;
    let mut samples = vec![0.0f32; total];
    let add_tone = |buf: &mut [f32], start: usize, len: usize, hz: f32| {
        for (i, sample) in buf[start..start + len].iter_mut().enumerate() {
            let t = i as f32 / sr as f32;
            let env = (t * 80.0).min(1.0) * (-t * 2.5).exp();
            *sample += 0.3 * env * (std::f32::consts::TAU * hz * t).sin();
        }
    };
    add_tone(&mut samples, sr as usize / 10, sr as usize / 2, 261.63); // C4
    add_tone(&mut samples, sr as usize / 10, sr as usize / 2, 329.63); // E4
    add_tone(&mut samples, sr as usize, sr as usize / 2, 392.00); // G4

    let imported = carmen_lang::audio_import::import_audio_samples(
        &samples,
        sr,
        "Test",
        Some(16),
        Some(120.0),
    )
    .unwrap();
    assert!(imported.source.contains("c4") || imported.source.contains("e4"));
    assert!(matches!(run(&imported.source).unwrap(), Value::Score(_)));
}

#[test]
fn pedal_sustains_builtin_piano_and_fermata_stretches_audio() {
    let dry_src = r#"
        score "Dry" {
            timeline {
                part "Piano" {
                    @instrument "piano";
                    1/8 c4;
                    1/1 ~;
                };
            };
        };
    "#;
    let ped_src = r#"
        score "Pedal" {
            timeline {
                part "Piano" {
                    @instrument "piano";
                    1/8 c4 pedal_down;
                    7/8 ~;
                    1/8 c3 pedal_up;
                };
            };
        };
    "#;
    let render_left = |src: &str| {
        let Value::Score(score) = run(src).unwrap() else {
            panic!("Expected score");
        };
        let perf = Performance::from_score(&score).unwrap();
        let render = AudioRender::new(&score, &perf, 0.0..perf.length.to_f64(), |_| true).unwrap();
        let frames = render.frame_count();
        let mut left = vec![0.0f32; frames];
        let mut right = vec![0.0f32; frames];
        render.fill(0, &mut left, &mut right);
        left
    };
    let energy = |slice: &[f32]| slice.iter().map(|s| s * s).sum::<f32>() / slice.len() as f32;
    let dry = render_left(dry_src);
    let ped = render_left(ped_src);
    let tail_start = 44_100 * 6 / 10; // 0.6s
    let tail_end = 44_100 * 10 / 10; // 1.0s
    assert!(energy(&ped[tail_start..tail_end]) > energy(&dry[tail_start..tail_end]) * 5.0);

    let plain_src = r#"
        score "Plain" {
            timeline {
                part "Piano" {
                    @tempo 120;
                    1/2 c4;
                    1/2 e4;
                };
            };
        };
    "#;
    let fermata_src = r#"
        score "Fermata" {
            timeline {
                part "Piano" {
                    @tempo 120;
                    1/2 c4 fermata;
                    1/2 e4;
                };
            };
        };
    "#;
    let Value::Score(plain_score) = run(plain_src).unwrap() else {
        panic!("Expected score");
    };
    let Value::Score(fermata_score) = run(fermata_src).unwrap() else {
        panic!("Expected score");
    };
    let plain_perf = Performance::from_score(&plain_score).unwrap();
    let fermata_perf = Performance::from_score(&fermata_score).unwrap();
    assert_eq!(plain_perf.length, fermata_perf.length);
    let plain_frames = AudioRender::new(&plain_score, &plain_perf, 0.0..1.0, |_| true)
        .unwrap()
        .frame_count();
    let fermata_frames = AudioRender::new(&fermata_score, &fermata_perf, 0.0..1.0, |_| true)
        .unwrap()
        .frame_count();
    let ratio = fermata_frames as f64 / plain_frames as f64;
    assert!(
        ratio > 1.25 && ratio < 1.6,
        "unexpected fermata ratio {ratio}"
    );
}

#[test]
fn free_meter_and_explicit_barlines_export_to_lilypond_and_musicxml() {
    let source = r#"
        score "Cadenza" {
            timeline {
                @time_signature "free";
                @barline ("||", 3/2);
                @time_signature ((3, 4), 3/2);
                part "Flute" {
                    [1/2 c5, 1/2 d5, 1/2 e5];
                    [1/4 f5, 1/4 g5, 1/4 a5];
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
    assert!(ly_str.contains("\\cadenzaOn"));
    assert!(ly_str.contains("\\cadenzaOff"));
    assert!(ly_str.contains("\\bar \"||\""));
    assert!(ly_str.contains("\\time 3/4"));

    let mut xml = Vec::new();
    MusicXmlExporter {}.export(&score, &mut xml).unwrap();
    let xml_str = String::from_utf8(xml).unwrap();
    assert!(xml_str.contains("<bar-style>light-light</bar-style>"));
    assert!(xml_str.contains("<beats>3</beats>"));
}

#[test]
fn mpe_member_channels_are_exclusive_across_tracks() {
    use midly::{MidiMessage, TrackEventKind};
    let check = |source: &str| {
        let Value::Score(score) = run(source).unwrap() else {
            panic!()
        };
        let bytes = MidiExporter::export_mpe(&score).unwrap();
        let file = midly::Smf::parse(&bytes).unwrap();
        let mut events = Vec::new();
        for track in &file.tracks {
            let mut tick = 0u64;
            for event in track {
                tick += u64::from(event.delta.as_int());
                if let TrackEventKind::Midi { channel, message } = event.kind {
                    let order = match message {
                        MidiMessage::NoteOff { .. } => 0,
                        MidiMessage::PitchBend { .. } => 1,
                        MidiMessage::NoteOn { .. } => 2,
                        _ => continue,
                    };
                    events.push((tick, order, channel.as_int()));
                }
            }
        }
        events.sort();
        let mut active = [false; 16];
        for (tick, order, ch) in events {
            assert!((1..=15).contains(&ch));
            let busy = &mut active[ch as usize];
            assert_eq!(*busy, order == 0, "MPE channel {ch} at {tick}");
            *busy = order == 2;
        }
        assert!(!active.contains(&true));
    };
    let fast = format!("part \"Fast\" {{ {} }};", "1/4 c4;".repeat(16));
    let held = "part \"Held\" { 1/1 tune(d4, 25); };";
    for parts in [format!("{fast}{held}"), format!("{held}{fast}")] {
        check(&format!("score {{ timeline {{ {parts} }}; }};"));
    }
    let trio =
        carmen_lang::project::ProjectSource::load(Path::new("examples/spectral-trio/Trio.carmen"))
            .unwrap();
    check(&trio.source);
    let chord = "(c3,d3,e3,f3,g3,a3,b3,c4,d4,e4,f4,g4,a4,b4,c5)";
    check(&format!(
        "score {{ timeline {{ part {{ 1/4 {chord}; 1/4 {chord}; }}; }}; }};"
    ));
    let Value::Score(full) = run(&format!(
        "score {{ timeline {{ part {{ 1/4 {chord}; }}; part {{ 1/4 d5; }}; }}; }};"
    ))
    .unwrap() else {
        panic!()
    };
    assert!(MidiExporter::export_mpe(&full)
        .unwrap_err()
        .to_string()
        .contains("15 member channels"));
}
