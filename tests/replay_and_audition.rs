use carmen_lang::audio::{AudioRender, LiveRender, SAMPLE_RATE};
use carmen_lang::audition::{render_source, render_source_window, SourceRender};
use carmen_lang::common::fraction::Fraction;
use carmen_lang::core::{MidiEvent, Score};
use carmen_lang::interpreter::{Interpreter, Value};
use carmen_lang::performance::{audition_score, Performance};
use carmen_lang::spectra::{inspect_json, Patch};
use carmen_lang::{run, run_with_interpreter, run_with_source_trace};

fn score(source: &str) -> Score {
    let Value::Score(score) = run_with_source_trace(source).unwrap() else {
        panic!("expected a score")
    };
    score
}

fn stereo(score: &Score, track: usize) -> [Vec<f32>; 2] {
    let perf = Performance::for_delivery(score).unwrap();
    let audio = AudioRender::new(score, &perf, 0.0..perf.length.to_f64(), |i| i == track).unwrap();
    let mut left = vec![0.0; audio.frame_count()];
    let mut right = left.clone();
    assert_eq!(audio.fill(0, &mut left, &mut right), left.len());
    [left, right]
}

#[test]
fn a_reset_before_a_repeat_sounds_like_pedal_up_on_every_pass() {
    let source = r#"score { @tempo 120; timeline {
        @repeat (1, 2, 3);
        part "Glass" {
            @synth spectra(harmonics = [1]);
            @midi_event (0, "cc", 64, 127);
            @midi_event (1/2, "cc", 121, 0);
            1/1 ~; 1/4 d4; 3/4 ~;
        };
    }; };"#;
    let reset = stereo(&score(source), 0);
    let lifted = stereo(&score(&source.replace("121, 0", "64, 0")), 0);
    let bar = 2 * SAMPLE_RATE as usize;
    for channel in 0..2 {
        assert_eq!(reset[channel].len(), 4 * bar);
        for pass in 1..=3 {
            let at = pass * bar;
            let segment = &reset[channel][at..at + bar];
            assert!(segment[..bar / 4].iter().any(|v| v.abs() > 0.001));
            assert!(segment[bar / 4..].iter().all(|&v| v == 0.0), "pass {pass}");
            assert!(segment == &lifted[channel][at..at + bar]);
        }
    }
}

#[test]
fn seeded_restarts_keep_mix_and_restore_only_controllers_after_the_last_reset() {
    for seed in 1u32..=24 {
        let draw = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let level = ((draw >> 12) % 60 + 50) as u8;
        let pedal = if draw & 1 == 0 { 127 } else { 0 };
        let plays = 2 + draw % 4;
        let source = format!(
            r#"score {{ timeline {{ @repeat (1, 2, {plays});
                part "Reeds" {{
                    @midi_event (0, "cc", 7, {level});
                    @midi_event (0, "cc", 10, 40);
                    @midi_event (0, "cc", 91, 22);
                    @midi_event (0, "cc", 1, 95);
                    @midi_event (0, "cc", 11, 41);
                    @midi_event (0, "cc", 43, 25);
                    @midi_event (0, "cc", 64, 127);
                    @midi_event (0, "bend", 1040);
                    @midi_event (1/4, "cc", 121, 0);
                    @midi_event (3/4, "cc", 66, 80);
                    @midi_event (3/4, "cc", 121, 0);
                    @midi_event (3/4, "cc", 11, {level});
                    @midi_event (3/4, "cc", 64, {pedal});
                    @midi_event (3/2, "cc", 1, 90);
                    @midi_event (3/2, "cc", 64, 127);
                    @midi_event (3/2, "bend", -1200);
                    1/1 ~; 1/4 d4; 3/4 ~;
                }};
            }}; }};"#
        );
        let perf = Performance::for_delivery(&score(&source)).unwrap();
        let events = &perf.tracks[0].midi_events;
        assert!(events.windows(2).all(|pair| pair[0].0 <= pair[1].0));
        for pass in 2..=plays {
            let at = Fraction::new(pass, 1);
            let mut state = [0; 128];
            let mut bend = 0;
            for &(_, event) in events.iter().take_while(|(time, _)| *time <= at) {
                match event {
                    MidiEvent::Control(121, _) => {
                        for cc in [1, 43, 64, 66] {
                            state[cc] = 0;
                        }
                        state[11] = 127;
                        bend = 0;
                    }
                    MidiEvent::Control(cc, value) => state[cc as usize] = value,
                    MidiEvent::Bend(value) => bend = value,
                    MidiEvent::Program(_) => {}
                }
            }
            assert_eq!([state[7], state[10], state[91]], [level, 40, 22]);
            assert_eq!([state[11], state[64]], [level, pedal]);
            assert_eq!([state[1], state[43], state[66]], [0, 0, 0], "seed {seed}");
            assert_eq!(bend, 0, "seed {seed}, pass {pass}");
        }
    }
}

#[test]
fn extracting_a_short_morph_keeps_authored_length_and_delivery_silence() {
    let source = r#"let bell = spectra(harmonics = [1, 0.4], target = [0.1, 1]);
        score { @tempo 120; timeline {
            part "Bell" { @synth bell;
                (1/2 d4) |> automate("morph", [(0, 1), (1/2, 0)]);
            };
            part "Long" { 1/1 d3; };
        }; };"#;
    for delayed in [false, true] {
        let source = if delayed {
            source.replace("@synth bell;", "@synth bell; @offset 1/4;")
        } else {
            source.to_owned()
        };
        let original = score(&source);
        let payload: serde_json::Value =
            serde_json::from_str(&inspect_json(&source, &original, 0).unwrap()).unwrap();
        let patch = payload["patch"].to_string();
        let expected = stereo(&original, 0);
        let default = source.replace(r#" |> automate("morph", [(0, 1), (1/2, 0)])"#, "");
        assert!(expected != stereo(&score(&default), 0));
        let extracted = original.player_part(1, 1).unwrap();
        let nested = extracted.player_part(1, 1).unwrap();
        for selected in [&original, &extracted, &nested] {
            assert_eq!(selected.total_duration(), Fraction::new(1, 1));
            let part = &selected.timeline.as_ref().unwrap().parts[0];
            assert_eq!(part.automation_duration(), Fraction::new(1, 2));
            Patch::from_json_for_track(&patch, selected, 0).unwrap();
            let perf = Performance::from_score(selected).unwrap();
            let mut live = LiveRender::new(selected, &perf, 0.0..1.0, 0, &patch, 0.0).unwrap();
            let mut left = vec![0.0; live.frame_count()];
            let mut right = left.clone();
            assert_eq!(live.fill(0, &mut left, &mut right), left.len());
            assert!(left == expected[0] && right == expected[1]);
            let end = SAMPLE_RATE as usize * if delayed { 3 } else { 2 } / 2;
            assert!(left[..end].iter().any(|v| v.abs() > 0.001));
            assert!(left[end..].iter().all(|&v| v == 0.0));
        }
        let explicit = source.replace("]);\n            };", "]); 1/4 ~;\n            };");
        assert!(run(&explicit).unwrap_err().to_string().contains("morph"));
    }
}

#[test]
fn standalone_staff_and_unbound_phrase_diagnose_the_automation_source() {
    for parameter in ["gain", "macro.missing"] {
        for (head, tail) in [("staff 1 {", "};"), ("", ""), ("[", "];")] {
            let separator = if head == "[" { "" } else { ";" };
            let source = format!(
                "let theme = 1/4 [d4, f, a, g];\n{head}\ntheme |> automate(\"{parameter}\", [(0, 0)]){separator}\n{tail}"
            );
            let error = run(&source).unwrap_err();
            assert_eq!(error.span.start.line, 3);
            assert_eq!(error.span.start.column, 1);
            assert!(error.to_string().contains("Spectra @synth"), "{error}");
            assert!(error.to_string().contains(parameter), "{error}");
            for attempt in [
                render_source(&source),
                render_source_window(&source, 0.0, 0.5),
            ] {
                assert!(matches!(attempt, Err(ref message) if message.contains("Spectra @synth")));
            }
        }
    }
}

#[test]
fn a_reusable_staff_binds_only_when_its_player_is_known() {
    let mut session = Interpreter::new();
    let staff = run_with_interpreter(
        &mut session,
        r#"let line = staff 1 { (1/4 d4) |> automate("gain", [(0, 0)]); };"#,
    )
    .unwrap();
    assert!(audition_score(&staff).is_none());
    assert!(run_with_interpreter(&mut session, "line;").is_err());
    let bound = run_with_interpreter(
        &mut session,
        "part { @synth spectra(harmonics = [1]); line; };",
    )
    .unwrap();
    let audio = stereo(&audition_score(&bound).unwrap(), 0);
    assert!(audio.iter().flatten().all(|&v| v == 0.0));
    assert!(matches!(
        render_source("staff 1 { 1/4 d4; };"),
        Ok(SourceRender::Audio { .. })
    ));
}
