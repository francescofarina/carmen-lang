use carmen_lang::audio::{AudioRender, AudioRenderOptions, SAMPLE_RATE};
use carmen_lang::core::Score;
use carmen_lang::exporter::{
    lilypond::LilyPondExporter, midi::MidiExporter, musicxml::MusicXmlExporter, Exporter,
};
use carmen_lang::interpreter::Value;
use carmen_lang::performance::Performance;
use carmen_lang::spectra::{edit_json, inspect_json, module_catalog_json, preview, Patch};
use carmen_lang::{run, run_with_source_trace};
use serde_json::{json, Value as Json};
use std::path::Path;

const GLASS: &str = r#"("spectra", [1, 0.3], (8, 120, 0.65, 40, [0.4, 1], 3200), [], [])"#;
const EXAMPLE: &str = include_str!("../../examples/spectra.carmen");
const ALTERNATE: &str = include_str!("../../examples/spectra-alternate.carmen");

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("Expected a score");
    };
    score
}

fn solo(metadata: &str) -> String {
    format!("score {{ @tempo 120; timeline {{ part \"Light\" {{ {metadata} 1/2 a4 mf; }}; }}; }};")
}

fn inspect(source: &str, track: usize) -> Json {
    serde_json::from_str(&inspect_json(source, &score(source), track).unwrap()).unwrap()
}

fn edit(source: &str, track: usize, inspection: &Json) -> Result<String, String> {
    edit_json(
        source,
        track,
        inspection["revision"].as_str().unwrap(),
        &inspection["patch"].to_string(),
    )
}

fn samples(render: &AudioRender) -> Vec<f32> {
    let mut left = vec![0.0; render.frame_count()];
    let mut right = left.clone();
    assert_eq!(render.fill(0, &mut left, &mut right), left.len());
    left
}

fn render(score: &Score) -> AudioRender {
    let performance = Performance::from_score(score).unwrap();
    AudioRender::new(
        score,
        &performance,
        0.0..performance.length.to_f64(),
        |_| true,
    )
    .unwrap()
}

#[test]
fn panel_patch_and_existing_additive_score_produce_identical_samples() {
    let old = solo("@harmonics [1, 0.3]; @synth (8, 120, 0.65, 40, [0.4, 1], 3200);");
    let before = inspect(&old, 0);
    assert_eq!(before["kind"], "legacy");
    let converted = edit(&old, 0, &before).unwrap();
    assert!(!converted.contains("@harmonics"));
    let source = solo(&format!("@synth {GLASS};"));
    let panel = inspect(&source, 0);
    assert_eq!(panel["patch"], before["patch"]);
    let expected = samples(&render(&score(&old)));
    assert_eq!(expected, samples(&render(&score(&converted))));
    let performance = Performance::from_score(&score(&source)).unwrap();
    let velocity = performance.tracks[0].notes[0].velocity;
    assert_eq!(
        expected,
        preview(&panel["patch"].to_string(), 69, velocity, 1.0).unwrap()
    );
    let plain = score(&solo(""));
    for exporter in [
        &MidiExporter {} as &dyn Exporter,
        &MusicXmlExporter {},
        &LilyPondExporter {},
    ] {
        let (mut original, mut patched) = (vec![], vec![]);
        exporter.export(&plain, &mut original).unwrap();
        exporter.export(&score(&source), &mut patched).unwrap();
        assert_eq!(original, patched);
    }
}

#[test]
fn bounded_cli_audition_and_stereo_wav_use_the_patched_voice() {
    use carmen_lang::audition::{render_source, SourceRender};

    let source = solo(&format!("@synth {GLASS};"));
    let SourceRender::Audio { wav, truncated, .. } = render_source(&source).unwrap() else {
        panic!("Expected playable audio");
    };
    assert!(!truncated);
    let mono = hound::WavReader::new(&wav[..]).unwrap();
    assert_eq!(mono.spec().sample_rate, SAMPLE_RATE);
    let render = render(&score(&source));
    let mut stereo = Vec::new();
    render.write_wav(&mut stereo).unwrap();
    let stereo = hound::WavReader::new(&stereo[..]).unwrap();
    assert_eq!(mono.duration(), stereo.duration());
    assert_eq!(stereo.spec().channels, 2);
    for (sample, left) in mono
        .into_samples::<i16>()
        .zip(stereo.into_samples::<f32>().step_by(2))
    {
        let expected = (left.unwrap() * f32::from(i16::MAX)) as i16;
        assert!(expected.abs_diff(sample.unwrap()) <= 1);
    }
}

#[test]
fn modulation_cables_change_the_same_voice_in_preview_and_playback() {
    let source = solo(&format!("@synth {GLASS};"));
    let mut data = inspect(&source, 0);
    let dry = samples(&render(&score(&source)));
    let velocity = Performance::from_score(&score(&source)).unwrap().tracks[0].notes[0].velocity;
    for (input, destination, rate) in [
        ("lfo", "morph", 4),
        ("envelope", "cutoff", 0),
        ("velocity", "gain", 0),
    ] {
        data["patch"]["routes"] =
            json!([{"source":input,"destination":destination,"depth":-0.8,"rate_hz":rate}]);
        let patched = edit(&source, 0, &data).unwrap();
        let actual = samples(&render(&score(&patched)));
        assert!(actual.iter().zip(&dry).any(|(a, b)| (a - b).abs() > 0.003));
        assert!(actual.iter().all(|v| v.abs() <= 0.25));
        assert_eq!(
            actual,
            preview(&data["patch"].to_string(), 69, velocity, 1.0).unwrap()
        );
    }
}

#[test]
fn rejects_unsafe_or_incompatible_modulators_and_lanes() {
    for routes in [
        r#"[("output", "gain", 0.5, 0)]"#,
        r#"[("alternate", "gain", 0.5, 0)]"#,
        r#"[("lfo", "lfo", 0.5, 2)]"#,
        r#"[("velocity", "gain", 0.2, 3)]"#,
        r#"[("envelope", "gain", 1.1, 0)]"#,
        r#"[("lfo", "gain", 1, 24)]"#,
        r#"[("lfo", "gain", 1, 2), ("lfo", "gain", 1, 3)]"#,
        r#"[("lfo", "cutoff", 1, 3)]"#,
        r#"[("lfo", "morph", 1, 3)]"#,
    ] {
        let patch = format!(r#"("spectra", [1], (0, 0, 1, 0, [], 0), {routes}, [])"#);
        assert!(run(&solo(&format!("@synth {patch};"))).is_err(), "{routes}");
    }
    for lanes in [
        r#"[("gain", [(1/2, 0.1), (2/4, 0.2)])]"#,
        r#"[("gain", [(1, 0.1), (0, 0.2)])]"#,
        r#"[("gain", [("1/0", 0.2)])]"#,
        r#"[("cutoff", [(0, 19)])]"#,
        r#"[("morph", [(0, -0.1)])]"#,
        r#"[("morph", [(0, 0.1)])]"#,
        r#"[("gain", [])]"#,
        r#"[("gain", [(0, 0)]), ("gain", [(1, 1)])]"#,
    ] {
        let patch = format!(r#"("spectra", [1], (0, 0, 1, 0, [], 0), [], {lanes})"#);
        assert!(run(&solo(&format!("@synth {patch};"))).is_err(), "{lanes}");
    }
    assert!(run(&solo(&format!("@harmonics [1]; @synth {GLASS};"))).is_err());
    assert!(run(&solo(&format!("@synth {GLASS}; @synth {GLASS};"))).is_err());
    let late = format!("let first = part {{ 1/4 c4; }}; let last = part {{ @synth {GLASS}; 1/4 a4; }}; first + last;");
    let error = run(&late).unwrap_err();
    assert!(error.to_string().contains("Spectra"), "{error}");
    let mut data = inspect(&solo(""), 0)["patch"].clone();
    for (pitch, vel, seconds) in [(128, 1, 0.1), (69, 0, 1.0), (69, 1, f64::NAN)] {
        assert!(preview(&data.to_string(), pitch, vel, seconds).is_err());
    }
    data["harmonics"] = json!([0, 0]);
    assert!(Patch::from_json(&data.to_string()).is_err());
    data["harmonics"] = json!([1]);
    data["lanes"] =
        json!([{"parameter":"gain","points":vec![json!({"time":"0/1","value":1});1025]}]);
    assert!(Patch::from_json(&data.to_string()).is_err());
}

#[test]
fn automation_interpolates_in_written_time_across_notes_tempos_and_free_meter() {
    let source = r#"score { timeline { @time_signature "free"; @tempo 120; @tempo (60, 1/2);
        part { @synth ("spectra", [1], (0, 0, 1, 0, [], 0), [], [("gain", [(0, 0), (1, 1)])]);
            1/2 a4; 1/2 a4; 1/4 a4;
        }; }; };"#;
    let dry = samples(&render(&score(
        &source.replace(r#"("gain", [(0, 0), (1, 1)])"#, ""),
    )));
    let wet = samples(&render(&score(source)));
    assert_eq!(wet.len(), SAMPLE_RATE as usize * 4);
    for (i, (&a, &b)) in dry.iter().zip(&wet).enumerate() {
        let seconds = i as f64 / f64::from(SAMPLE_RATE);
        let written = if seconds < 1.0 {
            seconds / 2.0
        } else {
            0.5 + (seconds - 1.0) / 4.0
        };
        assert!((b - a * written.min(1.0) as f32).abs() < 1e-7, "sample {i}");
    }
}

#[test]
fn repeat_expansion_replays_written_curves_and_retriggers_note_lfos() {
    let score = score(
        r#"score { timeline { @repeat (0, 1, 2); part {
        @synth ("spectra", [1, 1], (8, 10, 1, 40, [0, 1], 2000),
            [("lfo","gain",0.6,3.2)], [("morph", [(0, 0), (1, 1)])]);
        1/2 a4; 1/2 a4;
    }; }; };"#,
    );
    let perf = Performance::for_delivery(&score).unwrap();
    let actual = samples(&AudioRender::new(&score, &perf, 0.0..2.0, |_| true).unwrap());
    let half = actual.len() / 2;
    let first = &actual[160..half - 160];
    let second = &actual[half + 160..actual.len() - 160];
    assert!(first.iter().zip(second).all(|(a, b)| (a - b).abs() < 1e-7));
}

#[test]
fn arbitrary_seeks_and_uneven_chunks_share_the_score_clock() {
    let score = score(EXAMPLE);
    let perf = Performance::from_score(&score).unwrap();
    let full = samples(&render(&score));
    let start = 0.437;
    let origin = (start * f64::from(perf.tempos.values().next().copied().unwrap()) * 4.0
        / 1_000_000.0
        * f64::from(SAMPLE_RATE))
    .round() as usize;
    let clip = AudioRender::new(&score, &perf, start..2.0, |_| true).unwrap();
    let expected = samples(&clip);
    let end = expected.len() - 160;
    assert_eq!(&expected[160..end], &full[origin + 160..origin + end]);
    for pos in (0..expected.len()).step_by(251).rev() {
        let (mut left, mut right) = ([0.0; 251], [0.0; 251]);
        let count = clip.fill(pos, &mut left, &mut right);
        assert_eq!(left[..count], expected[pos..pos + count]);
    }
}

#[test]
fn seeking_after_note_off_reconstructs_pedal_held_spectra() {
    let source = format!(
        r#"score {{ timeline {{ part {{
        @synth {GLASS}; @midi_event (0, "cc", 64, 127); @midi_event (1, "cc", 64, 0);
        1/4 a4; 3/4 ~;
    }}; }}; }};"#
    );
    let score = score(&source);
    let perf = Performance::from_score(&score).unwrap();
    let full = samples(&render(&score));
    let clip = samples(&AudioRender::new(&score, &perf, 0.5..1.0, |_| true).unwrap());
    assert!(clip.iter().any(|v| v.abs() > 0.01));
    assert_eq!(clip[160..], full[SAMPLE_RATE as usize + 160..]);
}

#[test]
fn named_edit_is_shared_utf16_accurate_and_rejects_stale_or_other_tracks() {
    let source = format!("// 🎻 à deux\n{EXAMPLE}");
    let mut data = inspect(&source, 0);
    assert_eq!(data["name"], "glass");
    assert_eq!(data["editable"], true);
    let prefix = source.split_once("let glass = ").unwrap().0;
    assert_eq!(
        data["start"],
        (prefix.to_owned() + "let glass = ").encode_utf16().count()
    );
    assert_eq!(data["length"], inspect(&source, 1)["length"]);
    data["patch"]["lowpass_hz"] = json!(4800);
    assert!(edit(&format!(" {source}"), 0, &data).is_err());
    assert!(edit(&source, 1, &data).is_err());
    let edited = edit(&source, 0, &data).unwrap();
    assert!(edited.starts_with(prefix));
    assert_eq!(edited.matches("@synth glass;").count(), 2);
    for i in 0..2 {
        assert_eq!(
            inspect(&edited, i)["patch"]["lowpass_hz"].as_f64(),
            Some(4800.0)
        );
    }
}

#[test]
fn inserts_one_local_patch_and_round_trips_precise_lane_times() {
    let source = solo("");
    let mut data = inspect(&source, 0);
    assert_eq!(data["kind"], "default");
    assert_eq!(data["length"], 0);
    data["patch"]["lanes"] = json!([{"parameter":"cutoff","points":[
        {"time":"1/960","value":800.0},{"time":"17/3","value":5000.0}
    ]}]);
    let edited = edit(&source, 0, &data).unwrap();
    assert_eq!(edited.matches("@synth").count(), 1);
    assert_eq!(inspect(&edited, 0)["patch"], data["patch"]);
    assert_eq!(edit(&edited, 0, &inspect(&edited, 0)).unwrap(), edited);
}

#[test]
fn refuses_to_flatten_expressions_comments_or_indirect_part_uses() {
    for source in [
        include_str!("../fixtures/workspace/harmonic-envelope.carmen").to_string(),
        format!("let bright = 3200; let glass = {}; {}", GLASS.replace("3200", "bright"), solo("@synth glass;")),
        format!("def glass() {{ {GLASS}; }}; {}", solo("@synth glass();")),
        format!("let glass = {GLASS}; {}", solo(&format!("let glass = {GLASS}; @synth glass;"))),
        solo("@harmonics [1, // user's spectrum\n 0.3];"),
        format!("let voice = part {{ @synth {GLASS}; 1/2 a4; }}; score {{ timeline {{ voice; voice; }}; }};"),
    ] {
        let data = inspect(&source, 0);
        assert_eq!(data["editable"], false, "{source}");
        assert!(edit(&source, 0, &data).is_err());
    }
}

#[test]
fn explicit_soundfont_wins_but_default_bank_yields_to_spectra() {
    let source = solo(&format!("@synth {GLASS};"));
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/workspace");
    let bank = dir.join("audition-test.sf2");
    let with_bank = |source: &str| {
        let score = score(source);
        let perf = Performance::from_score(&score).unwrap();
        samples(
            &AudioRender::with_options(
                &score,
                &perf,
                0.0..0.5,
                |_| true,
                Some(&dir),
                &AudioRenderOptions {
                    default_soundfont: Some(&bank),
                    ..Default::default()
                },
            )
            .unwrap(),
        )
    };
    assert_eq!(samples(&render(&score(&source))), with_bank(&source));
    let explicit = format!(r#"{source} @soundfont (1, "Light", "audition-test.sf2", 0, 1);"#);
    let data = inspect(&explicit, 0);
    assert_eq!(data["kind"], "soundfont");
    assert_eq!(data["editable"], false);
    assert_ne!(with_bank(&source), with_bank(&explicit));
}

#[test]
fn concatenated_uses_block_only_local_sound_edits() {
    let pair = |metadata: &str| {
        format!(
            "let glass = {GLASS};
         let segment = part {{ {metadata} 1/4 a4; }};
         let ending = part {{ 1/4 d5; }};
         score {{ timeline {{ segment; segment + ending; }}; }};"
        )
    };
    for source in [pair(""), pair(&format!("@synth {GLASS};"))] {
        for track in 0..2 {
            let mut data = inspect(&source, track);
            assert_eq!(data["editable"], false);
            data["patch"]["harmonics"] = json!([0, 1]);
            assert!(edit(&source, track, &data).is_err());
        }
    }
    let source = pair("@synth glass;");
    let mut data = inspect(&source, 0);
    assert_eq!(data["name"], "glass");
    assert_eq!(data["editable"], true);
    data["patch"]["harmonics"] = json!([0, 1]);
    let edited = edit(&source, 0, &data).unwrap();
    assert_eq!(inspect(&edited, 1)["patch"]["harmonics"], json!([0.0, 1.0]));

    // Equal but independently declared patches are not shared.
    let separate = format!("score {{ timeline {{ part {{ @synth {GLASS}; 1/2 a4; }}; part {{ @synth {GLASS}; 1/2 a4; }}; }}; }};");
    let mut data = inspect(&separate, 0);
    data["patch"]["harmonics"] = json!([0, 1]);
    let edited = edit(&separate, 0, &data).unwrap();
    assert_eq!(inspect(&edited, 1)["patch"], inspect(&separate, 1)["patch"]);
}

#[test]
fn local_edit_rechecks_non_target_parts_even_without_a_matching_opening_span() {
    let source = format!(
        "let segment = part {{ @synth {GLASS}; 1/2 a4; }};
         let empty = part {{ @instrument \"Violin\"; }};
         score {{ timeline {{ segment; empty + segment; }}; }};"
    );
    let mut data = inspect(&source, 0);
    data["patch"]["harmonics"] = json!([0, 1]);
    assert!(edit(&source, 0, &data)
        .unwrap_err()
        .contains("another part"));
}

#[test]
fn reevaluation_cannot_upgrade_a_local_edit_to_a_shared_one() {
    let source = format!(
        "let glass = {GLASS}; score {{ timeline {{
            part {{ @synth glass; 1/2 a4; }}; part {{ @synth {GLASS}; 1/2 a4; }};
        }}; }};"
    );
    let mut reordered = score(&source);
    reordered.timeline.as_mut().unwrap().parts.swap(0, 1);
    let mut data: Json =
        serde_json::from_str(&inspect_json(&source, &reordered, 0).unwrap()).unwrap();
    assert_eq!(data["name"], "");
    data["patch"]["harmonics"] = json!([0, 1]);
    assert!(edit(&source, 0, &data).unwrap_err().contains("changed"));
}

#[test]
fn legacy_unity_lane_is_sample_exact_or_requires_explicit_replacement() {
    for (name, metadata, pitch, exact) in [
        ("Piano", "@synth (8, 120, 0.65, 40, [], 0);", "a4", false),
        ("Light", "@synth (8, 120, 0.65, 40, [], 0);", "a4", false),
        ("Piano", "@harmonics [1];", "a2", false),
        ("Light", "@harmonics [1, 0.4];", "a2", true),
        ("Violin", "@harmonics [1, 0.4];", "a2", true),
        (
            "Piano",
            "@synth (8, 120, 0.65, 40, [], 0); @harmonics [1];",
            "a2",
            true,
        ),
        (
            "Violin",
            "@synth (8, 120, 0.65, 40, [], 0); @harmonics [1];",
            "a2 mf muted",
            true,
        ),
    ] {
        let source = solo(metadata)
            .replace("Light", name)
            .replace("a4 mf", pitch);
        let before = samples(&render(&score(&source)));
        let mut data = inspect(&source, 0);
        assert_eq!(data["editable"], true);
        data["patch"]["lanes"] = json!([{"parameter":"gain","points":[{"time":"0/1","value":1}]}]);
        if !exact {
            assert_eq!(data["kind"], "legacyApproximation");
            assert!(edit(&source, 0, &data).unwrap_err().contains("Confirm"));
            data["patch"]["replace_legacy"] = json!(true);
        } else {
            assert_eq!(data["kind"], "legacy");
        }
        let edited = edit(&source, 0, &data).unwrap();
        assert!(!edited.contains("replace_legacy"));
        let after = samples(&render(&score(&edited)));
        assert_eq!(before == after, exact, "{source}");
        let energy = |samples: &[f32]| samples.iter().map(|&s| f64::from(s).powi(2)).sum::<f64>();
        assert!(energy(&before) > 0.0 && energy(&after) > 0.0);
        if !exact {
            assert!(energy(&after) < 0.8 * energy(&before), "{source}");
        }
    }
}

const MOVEMENTS: &str = include_str!("../fixtures/workspace/spectra-movements.carmen");

#[test]
fn extracted_movement_and_player_keep_written_lanes_repeats_and_seating() {
    use carmen_lang::common::fraction::Fraction;
    for source in [
        MOVEMENTS.to_owned(),
        MOVEMENTS.replace("movement \"Answer\"", "movement"),
    ] {
        let full = score(&source);
        let performance = Performance::for_delivery(&full).unwrap();
        let movement = full.movement_score(2).unwrap();
        for width in [0.0, 1.0] {
            let options = AudioRenderOptions {
                stereo_width: width,
                ..Default::default()
            };
            let reference = AudioRender::with_options(
                &full,
                &performance,
                2.0..4.0,
                |i| i == 1,
                None,
                &options,
            )
            .unwrap();
            let expected = samples(&reference);
            assert!(expected.iter().any(|x| x.abs() > 0.005));
            let half = expected.len() / 2;
            assert!(expected[..half] == expected[half..]);
            for selected in [
                &movement,
                &full.player_part(2, 1).unwrap(),
                &movement.player_part(1, 1).unwrap(),
            ] {
                assert_eq!(selected.total_duration(), Fraction::new(1, 1));
                let perf = Performance::for_delivery(selected).unwrap();
                assert_eq!(perf.length, Fraction::new(2, 1));
                assert_eq!(perf.meters[&Fraction::new(0, 1)], (2, 4));
                let render =
                    AudioRender::with_options(selected, &perf, 0.0..2.0, |_| true, None, &options)
                        .unwrap();
                assert_eq!(render.frame_count(), expected.len());
                for offset in (0..expected.len()).step_by(257).rev() {
                    let (mut l, mut r) = ([0.0; 257], [0.0; 257]);
                    let n = render.fill(offset, &mut l, &mut r);
                    assert!(expected[offset..offset + n]
                        .iter()
                        .zip(l)
                        .all(|(a, b)| (a - b).abs() < 1e-7));
                }
                let seek =
                    AudioRender::with_options(selected, &perf, 1.25..2.0, |_| true, None, &options)
                        .unwrap();
                let clip = samples(&seek);
                assert!(clip[160..] == expected[expected.len() - clip.len() + 160..]);
            }
        }
    }
}

#[test]
fn cli_movement_and_stem_wav_match_full_score_audio() {
    let wav = |args: &[&str]| {
        let output = std::process::Command::new(env!("CARGO_BIN_EXE_carmen"))
            .args(["--export", "wav"])
            .args(args)
            .arg("tests/fixtures/workspace/spectra-movements.carmen")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        hound::WavReader::new(output.stdout.as_slice())
            .unwrap()
            .into_samples::<f32>()
            .collect::<Result<Vec<_>, _>>()
            .unwrap()
    };
    let full = wav(&[]);
    let movement = wav(&["--movement", "2"]);
    let stem = wav(&["--movement", "2", "--part", "1"]);
    assert_eq!(movement.len(), 4 * SAMPLE_RATE as usize * 2);
    assert!(movement == stem);
    assert!(movement == full[2 * SAMPLE_RATE as usize * 2..]);
}

#[test]
fn preview_limits_sounding_pedal_frames_including_mixed_tracks() {
    use carmen_lang::{audition::render_source, core::Pitch};
    for count in [45, 60] {
        let pitches = (30..30 + count)
            .map(|midi| Pitch::from_midi(midi).source())
            .collect::<Vec<_>>()
            .join(", ");
        let other = if count == 45 { "part { 2/1 a4; };" } else { "" };
        let source = format!(
            r#"score {{ timeline {{ part {{
            @synth {GLASS}; @midi_event (0, "cc", 64, 127); @midi_event (2, "cc", 64, 0);
            1/128 ({pitches}); 2/1 ~;
        }}; {other} }}; }};"#
        );
        let perf = Performance::from_score(&score(&source)).unwrap();
        assert_eq!(perf.tracks[0].notes.len(), count as usize);
        let Err(message) = render_source(&source) else {
            panic!("Unbounded preview")
        };
        assert!(message.contains("too dense"), "{message}");
        let dry = source.replace(r#""cc", 64, 127"#, r#""cc", 64, 0"#);
        assert!(render_source(&dry).is_ok());
    }
}

#[test]
fn pedal_ends_on_reattack_or_pedal_up_without_extending_the_next_attack() {
    let source =
        |notes: &str| format!("score {{ timeline {{ part {{ @synth {GLASS}; {notes} }}; }}; }};");
    let held = source(
        r#"@midi_event (0, "cc", 64, 127); @midi_event (1, "cc", 64, 0);
        repeat([1/128 a4, 1/128 ~], 64); 1/8 a4; 1/8 ~;"#,
    );
    let written = source("repeat(1/64 a4, 64); 1/8 a4; 1/8 ~;");
    assert!(carmen_lang::audition::render_source(&held).is_ok());
    assert!(samples(&render(&score(&held))) == samples(&render(&score(&written))));
}

#[test]
fn named_spectra_call_matches_legacy_tuple_patch_and_round_trips_single_line() {
    let legacy = solo(&format!("@synth {GLASS};"));
    let named = solo(
        "@synth spectra(harmonics = [1, 0.3], attack = 8, decay = 120, sustain = 0.65, release = 40, target = [0.4, 1], cutoff = 3200);",
    );
    let a = inspect(&legacy, 0);
    let b = inspect(&named, 0);
    assert_eq!(a["patch"], b["patch"]);
    assert_eq!(b["editable"], true);
    let patch = Patch::from_json(&b["patch"].to_string()).unwrap();
    let src = patch.source();
    assert!(src.starts_with("spectra(") && !src.contains('\n'), "{src}");
    let edited = edit(&named, 0, &b).unwrap();
    assert!(edited.contains(&src), "{edited}");
    assert_eq!(
        samples(&render(&score(&legacy))),
        samples(&render(&score(&edited)))
    );
}

#[test]
fn alternate_catalog_exposes_only_contrast_and_control_output() {
    let catalog: Json = serde_json::from_str(&module_catalog_json()).unwrap();
    let alternate = catalog["modules"]
        .as_array()
        .unwrap()
        .iter()
        .find(|module| module["kind"] == "alternate")
        .unwrap();
    assert_eq!(
        *alternate,
        json!({
            "kind":"alternate", "label":"Alternate",
            "inputs":[{"id":"depth","type":"control"}],
            "outputs":[{"id":"out","type":"control"}],
            "parameters":[{"id":"depth","label":"Contrast","unit":"",
                "minimum":0.0,"maximum":1.0,"value":1.0}]
        })
    );
}

#[test]
fn alternate_round_trips_score_automation_and_macro_edits() {
    let mut data = inspect(ALTERNATE, 0);
    assert_eq!(data["editable"], true);
    assert_eq!(data["name"], "duet");
    let patch = &mut data["patch"];
    assert_eq!(patch["graph"]["modules"][2]["params"], json!({"depth":1.0}));
    assert_eq!(
        patch["graph"]["connections"][2],
        json!({"id":"switch","from":"turn.out","to":"blend.balance","amount":0.5})
    );
    assert_eq!(patch["lanes"][0]["parameter"], "turn.depth");
    let original = Patch::from_json(&patch.to_string()).unwrap();
    assert_eq!(original.json(), *patch);
    assert!(original.source().contains(r#"("turn", "alternate")"#));

    patch["graph"]["modules"][2]["params"]["depth"] = json!(0.375);
    patch["graph"]["connections"][2]["amount"] = json!(-0.5);
    patch["graph"]["macros"] = json!([{
        "id":"width", "label":"Width", "value":0.5,
        "targets":[{"parameter":"turn.depth","amount":0.25}]
    }]);
    let edited = edit(ALTERNATE, 0, &data).unwrap();
    assert!(edited.contains(r#"("turn", "alternate", [("depth", 0.375)])"#));
    assert!(edited.ends_with(ALTERNATE.split_once("score ").unwrap().1));
    let reopened = inspect(&edited, 0);
    assert_eq!(reopened["patch"], data["patch"]);
    assert_eq!(edit(&edited, 0, &reopened).unwrap(), edited);
}

#[test]
fn alternate_accepts_tuple_graphs_and_preserves_zero_contrast() {
    let source = solo(
        r#"@synth ("spectra", [1], (0, 0, 1, 0, [], 0), [], [], (
            [("tone", "sine"), ("turn", "alternate", 20, 40, [("depth", 0)]),
             ("wave", "lfo"), ("main", "output")],
            [("sound", "tone.out", "main.in", 1), ("side", "turn.out", "main.pan", 0.5),
             ("shape", "wave.out", "turn.depth", 0.75)], []
        ));"#,
    );
    let patch = inspect(&source, 0)["patch"].take();
    assert_eq!(patch["graph"]["modules"][1]["params"]["depth"], 0.0);
    let named = Patch::from_json(&patch.to_string()).unwrap().source();
    assert_eq!(
        inspect(&solo(&format!("@synth {named};")), 0)["patch"],
        patch
    );
}

#[test]
fn alternate_rejects_invalid_depths_and_audio_connections() {
    let original = inspect(ALTERNATE, 0)["patch"].take();
    for depth in [-0.01, 1.01] {
        let mut patch = original.clone();
        patch["graph"]["modules"][2]["params"]["depth"] = json!(depth);
        assert!(Patch::from_json(&patch.to_string()).is_err());
        let mut patch = original.clone();
        patch["lanes"][0]["points"][0]["value"] = json!(depth);
        assert!(Patch::from_json(&patch.to_string()).is_err());
    }
    for (from, to, error) in [
        ("turn.out", "blend.a", "audio source"),
        ("warm.out", "turn.depth", "control source"),
        ("warm.out", "turn.in", "Unknown input turn.in"),
    ] {
        let mut patch = original.clone();
        let cable = &mut patch["graph"]["connections"][0];
        cable["from"] = json!(from);
        cable["to"] = json!(to);
        let message = Patch::from_json(&patch.to_string()).unwrap_err();
        assert!(message.contains(error), "{message}");
    }
    for param in [r#"("depth", 2)"#, r#"("contrast", 1)"#] {
        let bad = ALTERNATE.replace(
            r#"("turn", "alternate")"#,
            &format!(r#"("turn", "alternate", [{param}])"#),
        );
        assert!(run(&bad).is_err(), "{param}");
    }
}
