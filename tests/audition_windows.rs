use carmen_lang::audio::{AudioRender, SAMPLE_RATE};
use carmen_lang::audition::{render_source_window, SourceRender, MAX_WINDOW_SOURCE_BYTES};
use carmen_lang::performance::{audition_score, Performance};
use serde_json::Value;
use std::collections::BTreeSet;

const DUET: &str = include_str!("../examples/countercurrent.carmen");
const PROGRAMS: &str = include_str!("../examples/instrument-study.carmen");
const HARMONICS: &str = include_str!("../examples/harmonic-envelope.carmen");
const SPECTRA: &str = include_str!("../examples/spectra-alternate.carmen");

fn window(source: &str, origin: f64, duration: f64) -> (Vec<u8>, Value) {
    let SourceRender::Audio {
        wav,
        notes_json,
        truncated,
    } = render_source_window(source, origin, duration).unwrap()
    else {
        panic!("expected audio");
    };
    let meta: Value = serde_json::from_str(&notes_json).unwrap();
    let reader = hound::WavReader::new(&wav[..]).unwrap();
    assert_eq!(reader.spec().channels, 2);
    assert_eq!(reader.spec().sample_rate, SAMPLE_RATE);
    assert!(reader.duration() <= 12 * SAMPLE_RATE + 1);
    assert_eq!(meta["origin"], origin);
    assert_eq!(meta["truncated"], truncated);
    assert!(meta["duration"].as_f64().unwrap() <= duration + 1e-8);
    (wav, meta)
}

#[test]
fn arbitrary_window_matches_the_shared_stereo_renderer_and_tracks() {
    let (wav, meta) = window(DUET, 15.0, 12.0);
    let score = audition_score(&carmen_lang::run(DUET).unwrap()).unwrap();
    let performance = Performance::from_score(&score).unwrap();
    let render = AudioRender::new(&score, &performance, 6.0..10.8, |_| true).unwrap();
    let mut expected = Vec::new();
    render.write_wav(&mut expected).unwrap();
    assert!(wav == expected);
    assert_eq!(meta["totalDuration"], 30.0);
    assert_eq!(meta["duration"], 12.0);
    assert_eq!(meta["tracks"][0]["name"], "Flute");
    assert_eq!(meta["tracks"][1]["name"], "Cello");
    let onsets = |track: usize| {
        meta["notes"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|n| n["track"] == track && n["attack"] == true)
            .map(|n| n["at"].as_f64().unwrap().to_bits())
            .collect::<BTreeSet<_>>()
    };
    assert_eq!(onsets(0).intersection(&onsets(1)).count(), 16);
    let (_, end) = window(DUET, 29.75, 12.0);
    assert_eq!(meta["notationClock"], end["notationClock"]);
    assert_eq!(end["duration"], 0.25);
    assert_eq!(end["truncated"], false);
    assert_eq!(end["notes"][0]["attack"], false);
    assert_eq!(end["notes"][0]["start"], 0.0);
}

#[test]
fn notation_clock_uses_the_written_grid_with_performed_tempo() {
    let score = "score { @tempo 120; timeline { part { 1/1 d4 fermata; 1/1 a4; }; }; };";
    let (_, meta) = window(score, 3.5, 0.5);
    assert_eq!(
        meta["notationClock"],
        serde_json::json!([[0.0, 0.0, 1, 0], [4.0, 3.5, 1, 1], [8.0, 5.5, 0, 1]])
    );
    assert_eq!(meta["notes"][0]["at"], meta["notationClock"][1][1]);
}

#[test]
fn authored_programs_synth_and_expression_survive_early_and_late_windows() {
    let mut timbres = BTreeSet::new();
    for (i, program) in [1, 46, 43, 74].into_iter().enumerate() {
        let (wav, meta) = window(PROGRAMS, i as f64 * 2.5, 2.5);
        assert_eq!(meta["notes"][0]["program"], program);
        assert!(timbres.insert(wav));
    }
    let filtered = HARMONICS.replace("filtered(0,", "filtered(1,");
    let (dry, notes) = window(HARMONICS, 0.4, 1.0);
    let (wet, filtered_notes) = window(&filtered, 0.4, 1.0);
    assert_eq!(notes, filtered_notes);
    assert!(dry != wet);
    assert_eq!(notes["tracks"][0]["route"], "synth");
    let (audio, meta) = window(SPECTRA, 1.0, 1.0);
    assert_eq!(meta["tracks"][0]["route"], "spectra");
    assert!(audio[56..].iter().any(|&b| b != 0));
    let src = "score { @tempo 120; timeline { part { 1/2 tune(e4, -25) fp; 1/2 d4 f; }; }; };";
    let (_, meta) = window(src, 0.125, 1.1);
    let held = &meta["notes"][0];
    assert_eq!(held["cents"], -25);
    assert_eq!(held["attack"], false);
    assert_eq!(held["at"], 0.0);
    assert_eq!(held["writtenEnd"], 1.0);
    assert!(held["velocity"].as_u64().unwrap() > 0);
    assert!(!held["expression"].as_array().unwrap().is_empty());
}

#[test]
fn tempo_change_and_pedal_preceding_the_window_keep_absolute_time() {
    let score = r#"score {
        @tempo 120;
        timeline {
            @tempo (60, 1/1);
            part "Keys" {
                @midi_event (0, "cc", 64, 127);
                @midi_event (1, "cc", 64, 0);
                @midi_event (1/2, "program", 74);
                1/4 a4; 3/4 ~; 1/2 [e5, d];
            };
        };
    };"#;
    let (samples, meta) = window(score, 1.75, 1.0);
    assert_eq!(meta["totalDuration"], 6.0);
    assert_eq!(meta["notes"].as_array().unwrap().len(), 1);
    assert_eq!(meta["notes"][0]["program"], 74);
    assert_eq!(meta["notes"][0]["start"], 0.25);
    assert_eq!(meta["notes"][0]["at"], 2.0);
    assert_eq!(meta["notes"][0]["gateEnd"], 4.0);
    let held = &samples[56..56 + 1024 * 8];
    assert!(held.iter().any(|&byte| byte != 0), "missing pedal history");
}

#[test]
fn refuses_invalid_or_unbounded_requests_and_unavailable_resources() {
    for (at, seconds) in [
        (-1.0, 1.0),
        (f64::NAN, 1.0),
        (f64::INFINITY, 1.0),
        (30.0, 1.0),
        (0.0, 0.0),
        (0.0, f64::NAN),
        (0.0, 12.01),
        (0.0, f64::INFINITY),
    ] {
        assert!(render_source_window(DUET, at, seconds).is_err());
    }
    let large = " ".repeat(MAX_WINDOW_SOURCE_BYTES + 1);
    let bank = format!("{DUET}\n@soundfont (1, \"Cello\", \"Cello.sf2\", 0, 43);");
    let controller = PROGRAMS.replace("\"program\", 46", "\"cc\", 0, 1");
    let dense = "score { @tempo 20; timeline { part { 1/1 (c2,d,e,f,g,a,b,c3,d,e,f,g,a,b,c4,d,e,f,g); }; }; };";
    for (source, message) in [
        (large.as_str(), "256 KiB"),
        (bank.as_str(), "SoundFont"),
        (controller.as_str(), "MIDI controller"),
        (dense, "dense"),
    ] {
        let error = render_source_window(source, 0.0, 12.0).err().unwrap();
        assert!(error.contains(message), "{error}");
    }
    assert!(matches!(
        render_source_window("3 + 4;", 0.0, 12.0),
        Ok(SourceRender::Value(v)) if v == "7"
    ));
}

#[test]
fn seeded_seeks_keep_note_gates_without_inventing_attacks() {
    let mut seed = 0x3156_u32;
    for _ in 0..24 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let at = f64::from(seed % 29_000) / 1000.0;
        let (_, meta) = window(DUET, at, 0.25);
        for note in meta["notes"].as_array().unwrap() {
            let onset = note["at"].as_f64().unwrap();
            assert_eq!(note["attack"], onset >= at);
            let start = note["start"].as_f64().unwrap();
            let end = note["end"].as_f64().unwrap();
            assert!(start >= 0.0 && start < end && end <= 0.25 + 1e-8);
            assert!((start - (onset - at).max(0.0)).abs() < 1e-8);
        }
    }
}
